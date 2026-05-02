(in-package #:crdt)

;;; PN-Counter — a positive-negative counter implemented as a pair of
;;; G-Counters.  The positive G-Counter tracks increments; the negative
;;; one tracks decrements.  The observable value is their difference.

(defstruct (pn-counter (:constructor %make-pn-counter))
  "Positive-negative counter: a pair of G-Counters.
   Count = p-counter - n-counter, so negative results are possible."
  (p-counter (make-g-counter) :type g-counter)
  (n-counter (make-g-counter) :type g-counter))

(defun make-pn-counter ()
  "Return a new PN-Counter with both G-Counters initialised."
  (%make-pn-counter))

(defun pn-counter-inc (pn)
  "Increment PN by 1."
  (pn-counter-inc-val pn 1))

(defun pn-counter-inc-val (pn delta)
  "Increment PN by DELTA.  DELTA must be >= 0."
  (g-counter-inc-val (pn-counter-p-counter pn) delta))

(defun pn-counter-dec (pn)
  "Decrement PN by 1."
  (pn-counter-dec-val pn 1))

(defun pn-counter-dec-val (pn delta)
  "Decrement PN by DELTA.  DELTA must be >= 0."
  (g-counter-inc-val (pn-counter-n-counter pn) delta))

(defun pn-counter-count (pn)
  "Return the net count (increments minus decrements)."
  (- (g-counter-count (pn-counter-p-counter pn))
     (g-counter-count (pn-counter-n-counter pn))))

(defun pn-counter-merge (pn other)
  "Merge OTHER into PN in-place."
  (g-counter-merge (pn-counter-p-counter pn) (pn-counter-p-counter other))
  (g-counter-merge (pn-counter-n-counter pn) (pn-counter-n-counter other)))
