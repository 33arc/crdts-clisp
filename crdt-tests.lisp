;;; crdt-tests.lisp — port of every Go test in the repository.
;;;
;;; Run with:
;;;   sbcl --load crdt-tests.lisp
;;;
;;; The test framework is a tiny home-grown one so there are no
;;; external dependencies.

(load (merge-pathnames "package.lisp"     *load-pathname*))
(load (merge-pathnames "g-counter.lisp"   *load-pathname*))
(load (merge-pathnames "pn-counter.lisp"  *load-pathname*))
(load (merge-pathnames "g-set.lisp"       *load-pathname*))
(load (merge-pathnames "twophase-set.lisp" *load-pathname*))
(load (merge-pathnames "lww-e-set.lisp"   *load-pathname*))
(load (merge-pathnames "or-set.lisp"      *load-pathname*))

(in-package #:crdt)

;;;; ---------------------------------------------------------------------------
;;;; Minimal test framework
;;;; ---------------------------------------------------------------------------

(defvar *pass-count* 0)
(defvar *fail-count* 0)
(defvar *current-test* "(unknown)")

(defmacro deftest (name &body body)
  `(progn
     (setf *current-test* ,(string name))
     (format t "~%=== ~a~%" ,(string name))
     ,@body))

(defmacro is (form &optional message)
  `(if ,form
       (progn (incf *pass-count*)
              (format t "  PASS~@[ — ~a~]~%" ,message))
       (progn (incf *fail-count*)
              (format t "  FAIL — ~@[~a — ~]form: ~s~%" ,message ',form))))

(defmacro is-not (form &optional message)
  `(is (not ,form) ,message))

(defmacro signals (condition-type &body body)
  `(let ((fired nil))
     (handler-case (progn ,@body)
       (,condition-type () (setf fired t))
       (error (e) (format t "  FAIL — expected ~a, got ~a~%" ',condition-type e)))
     (is fired (format nil "expected ~a to be signalled" ',condition-type))))

(defmacro panics (&body body)
  "Check that BODY signals an ERROR (analogous to Go's panic)."
  `(let ((fired nil))
     (handler-case (progn ,@body)
       (error () (setf fired t)))
     (is fired "expected an error/panic")))

;;;; ---------------------------------------------------------------------------
;;;; G-Counter tests  (g_counter_test.go)
;;;; ---------------------------------------------------------------------------

(deftest test-g-counter
  (dolist (tt '((5  10 15)
                (10 5  15)
                (100 100 200)
                (1   2   3)))
    (destructuring-bind (incs-one incs-two result) tt
      (let ((g1 (make-g-counter))
            (g2 (make-g-counter)))
        (dotimes (_ incs-one) (g-counter-inc g1))
        (dotimes (_ incs-two) (g-counter-inc g2))
        (g-counter-merge g1 g2)
        (is (= (g-counter-count g1) result)
            (format nil "g1 count after merge: expected ~d" result))
        (g-counter-merge g2 g1)
        (is (= (g-counter-count g2) result)
            (format nil "g2 count after merge: expected ~d" result))))))

(deftest test-g-counter-invalid-input
  (let ((gc (make-g-counter)))
    (panics (g-counter-inc-val gc -5))))

;;;; ---------------------------------------------------------------------------
;;;; PN-Counter tests  (pn_counter_test.go)
;;;; ---------------------------------------------------------------------------

(deftest test-pn-counter
  (dolist (tt '((5 5 6 6   0)
                (5 6 7 8  -2)
                (8 7 6 5   2)
                (5 0 6 0  11)
                (0 5 0 6 -11)))
    (destructuring-bind (inc1 dec1 inc2 dec2 result) tt
      (let ((p1 (make-pn-counter))
            (p2 (make-pn-counter)))
        (dotimes (_ inc1) (pn-counter-inc p1))
        (dotimes (_ dec1) (pn-counter-dec p1))
        (dotimes (_ inc2) (pn-counter-inc p2))
        (dotimes (_ dec2) (pn-counter-dec p2))
        (pn-counter-merge p1 p2)
        (is (= (pn-counter-count p1) result)
            (format nil "p1 after merge: expected ~d" result))
        (pn-counter-merge p2 p1)
        (is (= (pn-counter-count p2) result)
            (format nil "p2 after merge: expected ~d" result))))))

(deftest test-pn-counter-invalid-p
  (let ((pn (make-pn-counter)))
    (panics (pn-counter-inc-val pn -5))))

(deftest test-pn-counter-invalid-n
  (let ((pn (make-pn-counter)))
    (panics (pn-counter-dec-val pn -5))))

;;;; ---------------------------------------------------------------------------
;;;; G-Set tests  (g_set_test.go)
;;;; ---------------------------------------------------------------------------

(deftest test-g-set-add-contains
  (let ((gs (make-g-set))
        (elem "some-test-element"))
    (is-not (set-contains gs elem) "set should not contain elem yet")
    (set-add gs elem)
    (is     (set-contains gs elem) "set should contain elem after add")
    (is (= (g-set-len gs) 1) "set should have length 1")))

(deftest test-g-set-elems
  (dolist (tt '(() (1) (1 2 3) (1 100 1000 -1)
                ("alpha") ("alpha" "beta") ("alpha" "beta" 1 2)))
    (let ((gs (make-g-set))
          (expected (make-hash-table :test #'equal)))
      (dolist (e tt)
        (setf (gethash e expected) t)
        (set-add gs e))
      (let ((actual (make-hash-table :test #'equal)))
        (dolist (e (g-set-elems gs))
          (setf (gethash e actual) t))
        (is (= (hash-table-count expected) (hash-table-count actual))
            "elem count matches")))))

;;;; ---------------------------------------------------------------------------
;;;; TwoPhase-Set tests  (twophase_set_test.go)
;;;; ---------------------------------------------------------------------------

(deftest test-twophase-set-add
  (let ((tp (make-twophase-set))
        (elem "some-test-element"))
    (is-not (twophase-set-contains tp elem) "should not contain before add")
    (twophase-set-add tp elem)
    (is     (twophase-set-contains tp elem) "should contain after add")))

(deftest test-twophase-set-add-remove
  ;; add then remove
  (let ((tp (make-twophase-set))
        (elem "test-element"))
    (is-not (twophase-set-contains tp elem))
    (twophase-set-add    tp elem)
    (twophase-set-remove tp elem)
    (is-not (twophase-set-contains tp elem) "should not contain after remove"))
  ;; remove then add (commutative: still absent)
  (let ((tp (make-twophase-set))
        (elem "test-element"))
    (twophase-set-remove tp elem)
    (twophase-set-add    tp elem)
    (is-not (twophase-set-contains tp elem) "remove wins regardless of order")))

;;;; ---------------------------------------------------------------------------
;;;; LWW-E-Set tests  (lww_e_set_test.go)
;;;; ---------------------------------------------------------------------------

;;; Mock clock — a counter we advance manually.
(let ((mock-time 0))
  (defun reset-mock-clock () (setf mock-time 0))
  (defun advance-mock-clock (delta) (incf mock-time delta))
  (defun mock-clock () mock-time))

(deftest test-lww-e-set-add-contains
  (let ((lw (make-lww-set)))
    (setf (lww-set-clock lw) #'mock-clock)
    (reset-mock-clock)
    (let ((obj "object1"))
      (is-not (lww-set-contains lw obj) "should not contain before add")
      (lww-set-add lw obj)
      (is     (lww-set-contains lw obj) "should contain after add"))))

(deftest test-lww-e-set-add-remove-contains
  (let ((lw (make-lww-set)))
    (setf (lww-set-clock lw) #'mock-clock)
    (reset-mock-clock)
    (let ((obj "object2"))
      (lww-set-add    lw obj)
      (advance-mock-clock 1)         ; remove is strictly later
      (lww-set-remove lw obj)
      (is-not (lww-set-contains lw obj) "should not contain after later remove"))))

(deftest test-invalid-bias
  ;; Constructor rejects invalid bias
  (signals no-such-bias
    (make-lww-set-with-bias :invalid))
  ;; Internal struct with invalid bias always returns false
  (let ((lw (%make-lww-set :bias :invalid :clock #'mock-clock)))
    (reset-mock-clock)
    (lww-set-add lw "object1")
    (advance-mock-clock -60)           ; remove in the past
    (lww-set-remove lw "object1")
    (is-not (lww-set-contains lw "object1")
            "invalid bias should always return false")))

(deftest test-lww-e-set-add-remove-conflict
  ;; Test cases mirror the Go table-driven test exactly.
  ;; Each case: (bias object clock-delta-before-remove expected-contains?)
  (dolist (tt `((:add    "object2"  0  t)
                (:remove "object3"  0  nil)
                (:add    "object4"  1  nil)   ; remove 1 tick later
                (:add    "object5" -1  t)     ; remove 1 tick earlier
                (:remove "object6"  1  nil)
                (:remove "object7" -1  t)))
    (destructuring-bind (bias obj delta expected) tt
      (let ((lw (make-lww-set-with-bias bias)))
        (reset-mock-clock)
        (setf (lww-set-clock lw) #'mock-clock)
        (lww-set-add lw obj)
        (advance-mock-clock delta)
        (lww-set-remove lw obj)
        (if expected
            (is     (lww-set-contains lw obj)
                    (format nil "bias=~a obj=~a delta=~a should be present" bias obj delta))
            (is-not (lww-set-contains lw obj)
                    (format nil "bias=~a obj=~a delta=~a should be absent" bias obj delta)))))))

(deftest test-lww-e-set-merge
  ;; Mirrors the Go TestLWWESetMerge table.
  (labels ((build-lww (ops)
             ;; ops is an alist of (element . (op . absolute-tick))
             ;; op is :add or :remove
             (let ((lw (make-lww-set)))
               (reset-mock-clock)
               (setf (lww-set-clock lw) #'mock-clock)
               (let ((prev 0))
                 (dolist (entry ops)
                   (destructuring-bind (elem op . tick) entry
                     (advance-mock-clock (- tick prev))
                     (setf prev tick)
                     (ecase op
                       (:add    (lww-set-add    lw elem))
                       (:remove (lww-set-remove lw elem))))))
               lw)))
    (dolist (tt
             ;; (ops-one ops-two valid-set invalid-set)
             `((
                ;; map1
                (("object1" :add . 1) ("object2" :add . 2))
                ;; map2
                (("object1" :remove . 2) ("object2" :remove . 2))
                ("object2") ("object1"))
               (
                (("object1" :add . 1) ("object2" :remove . 2))
                (("object3" :add . 1) ("object4" :remove . 2))
                ("object1" "object3") ("object2" "object4"))
               (
                (("object1" :add . 1) ("object2" :add . 3))
                (("object1" :add . 2) ("object2" :add . 2))
                ("object1" "object2") ())
               (
                (("object1" :remove . 1) ("object2" :remove . 3))
                (("object1" :remove . 2) ("object2" :remove . 2))
                () ("object1" "object2"))))
      (destructuring-bind (ops1 ops2 valid invalid) tt
        (let ((lw1 (build-lww ops1))
              (lw2 (build-lww ops2)))
          (lww-set-merge lw1 lw2)
          (dolist (obj valid)
            (is (lww-set-contains lw1 obj)
                (format nil "merged set should contain ~a" obj)))
          (dolist (obj invalid)
            (is-not (lww-set-contains lw1 obj)
                    (format nil "merged set should NOT contain ~a" obj))))))))

;;;; ---------------------------------------------------------------------------
;;;; OR-Set tests  (or_set_test.go)
;;;; ---------------------------------------------------------------------------

(deftest test-or-set-add-contains
  (let ((os (make-or-set))
        (v  "object"))
    (is-not (or-set-contains os v) "should not contain before add")
    (or-set-add os v)
    (is     (or-set-contains os v) "should contain after add")))

(deftest test-or-set-add-remove-contains
  (let ((os (make-or-set))
        (v  "object"))
    (or-set-add    os v)
    (or-set-remove os v)
    (is-not (or-set-contains os v) "should not contain after remove")))

(deftest test-or-set-add-remove-add-contains
  (let ((os (make-or-set))
        (v  "object"))
    (or-set-add    os v)
    (or-set-remove os v)
    (or-set-add    os v)
    (is (or-set-contains os v) "re-add after remove should be present")))

(deftest test-or-set-add-add-remove-contains
  (let ((os (make-or-set))
        (v  "object"))
    (or-set-add    os v)
    (or-set-add    os v)
    (or-set-remove os v)
    (is-not (or-set-contains os v)
            "remove after double-add should remove all tags")))

(deftest test-or-set-merge
  (labels ((make-os-from (adds rms)
             (let ((os (make-or-set)))
               (dolist (a adds) (or-set-add    os a))
               (dolist (r rms)  (or-set-remove os r))
               os)))
    (dolist (tt
             ;; (adds1 rms1 adds2 rms2 valid invalid)
             `((("object1") ()         ()         ("object1") ("object1") ())
               (()          ("object1") ("object1") ()         ("object1") ())
               (("object1") ("object1") ()         ()          ()         ("object1"))
               (()          ()          ("object1") ("object1") ()         ("object1"))
               (("object2") ("object1") ("object1") ("object2") ("object1" "object2") ())
               (("object2" "object1") ("object1")
                ("object1" "object2") ("object2")
                ("object1" "object2") ())
               (("object2" "object1") ("object1" "object2")
                ("object1" "object2") ("object2" "object1")
                () ("object1" "object2"))))
      (destructuring-bind (adds1 rms1 adds2 rms2 valid invalid) tt
        (let ((os1 (make-os-from adds1 rms1))
              (os2 (make-os-from adds2 rms2)))
          (or-set-merge os1 os2)
          (dolist (obj valid)
            (is (or-set-contains os1 obj)
                (format nil "merged or-set should contain ~a" obj)))
          (dolist (obj invalid)
            (is-not (or-set-contains os1 obj)
                    (format nil "merged or-set should NOT contain ~a" obj))))))))

;;;; ---------------------------------------------------------------------------
;;;; Summary
;;;; ---------------------------------------------------------------------------

(format t "~%~%Results: ~d passed, ~d failed~%"
        *pass-count* *fail-count*)

(when (> *fail-count* 0)
  (format t "SOME TESTS FAILED~%")
  (sb-ext:exit :code 1))

(format t "ALL TESTS PASSED~%")
