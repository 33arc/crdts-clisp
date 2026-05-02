(in-package #:crdt)

;;; LWW-E-Set — Last-Write-Wins Element Set.
;;;
;;; Each element is associated with a timestamp in both an add-map and
;;; a remove-map.  Conflict resolution (when add and remove timestamps
;;; are equal) is governed by a bias:
;;;   :add    — concurrent add wins
;;;   :remove — concurrent remove wins
;;;
;;; Time is represented as a universal time integer (seconds since
;;; 1900-01-01).  A pluggable clock function makes the implementation
;;; testable without real wall-clock dependencies.

(defconstant +bias-add+    :add
  "Bias that favours additions on timestamp ties.")
(defconstant +bias-remove+ :remove
  "Bias that favours removals on timestamp ties.")

(define-condition no-such-bias (error)
  ((bias :initarg :bias :reader no-such-bias-value))
  (:report (lambda (c s)
             (format s "no such bias: ~s" (no-such-bias-value c)))))

(defstruct (lww-set (:constructor %make-lww-set))
  "Last-Write-Wins Element Set."
  (add-map  (make-hash-table :test #'equal) :type hash-table)
  (rm-map   (make-hash-table :test #'equal) :type hash-table)
  (bias     +bias-add+)
  ;; clock is a zero-argument function returning an integer timestamp
  (clock    #'get-universal-time :type function))

(defun %validate-bias (bias)
  (unless (member bias (list +bias-add+ +bias-remove+))
    (error 'no-such-bias :bias bias)))

(defun make-lww-set ()
  "Return a new LWW-E-Set with add bias."
  (make-lww-set-with-bias +bias-add+))

(defun make-lww-set-with-bias (bias)
  "Return a new LWW-E-Set using BIAS (:add or :remove).
   Signals NO-SUCH-BIAS if BIAS is invalid."
  (%validate-bias bias)
  (%make-lww-set :bias bias))

(defun lww-set-add (lw value)
  "Record VALUE as added at the current clock time."
  (setf (gethash value (lww-set-add-map lw))
        (funcall (lww-set-clock lw))))

(defun lww-set-remove (lw value)
  "Record VALUE as removed at the current clock time."
  (setf (gethash value (lww-set-rm-map lw))
        (funcall (lww-set-clock lw))))

(defun lww-set-contains (lw value)
  "Return true if VALUE is currently a member of LW."
  (multiple-value-bind (add-time add-ok)
      (gethash value (lww-set-add-map lw))
    ;; Not in add-map → definitely absent.
    (unless add-ok (return-from lww-set-contains nil))
    (multiple-value-bind (rm-time rm-ok)
        (gethash value (lww-set-rm-map lw))
      ;; In add-map but not remove-map → definitely present.
      (unless rm-ok (return-from lww-set-contains t))
      (case (lww-set-bias lw)
        (:add    (>= add-time rm-time))   ; add wins on ties
        (:remove (>  add-time rm-time)))))) ; nil for invalid bias

(defun %merge-timestamp-maps (dest src)
  "Merge SRC hash-table into DEST, keeping the larger timestamp."
  (maphash
   (lambda (elem ts)
     (let ((existing (gethash elem dest)))
       (when (or (null existing) (> ts existing))
         (setf (gethash elem dest) ts))))
   src))

(defun lww-set-merge (lw other)
  "Merge OTHER into LW in-place, keeping the latest timestamps."
  (%merge-timestamp-maps (lww-set-add-map lw) (lww-set-add-map other))
  (%merge-timestamp-maps (lww-set-rm-map  lw) (lww-set-rm-map  other)))

;;; JSON serialisation ---------------------------------------------------

(defun %bias-string (bias)
  (ecase bias
    (:add    "a")
    (:remove "r")))

(defun lww-set-to-json (lw)
  "Return a JSON string for LW matching the Go MarshalJSON output."
  ;; Collect all unique elements across both maps.
  (let ((elems '()))
    (maphash (lambda (k v) (declare (ignore v)) (pushnew k elems :test #'equal))
             (lww-set-add-map lw))
    (maphash (lambda (k v) (declare (ignore v)) (pushnew k elems :test #'equal))
             (lww-set-rm-map lw))
    ;; Build element JSON objects.
    (let ((parts
           (loop for el in (sort elems #'string< :key #'princ-to-string)
                 collect
                 (let ((ta (gethash el (lww-set-add-map lw)))
                       (td (gethash el (lww-set-rm-map  lw))))
                   (cond
                     ((and ta td)
                      (format nil "{\"el\":~a,\"ta\":~d,\"td\":~d}"
                              (encode-json-value el) ta td))
                     (ta
                      (format nil "{\"el\":~a,\"ta\":~d}"
                              (encode-json-value el) ta))
                     (td
                      (format nil "{\"el\":~a,\"td\":~d}"
                              (encode-json-value el) td)))))))
      (format nil "{\"type\":\"lww-e-set\",\"bias\":\"~a\",\"e\":[~{~a~^,~}]}"
              (%bias-string (lww-set-bias lw))
              parts))))
