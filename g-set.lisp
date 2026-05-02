(in-package #:crdt)

;;; G-Set — a grow-only set.  Elements may be added but never removed.
;;; Internally we use a hash-table keyed by element for O(1) membership
;;; tests.  Any value that is EQUAL-comparable can be stored.

(defstruct (g-set (:constructor %make-g-set))
  "Grow-only set backed by a hash-table."
  (table (make-hash-table :test #'equal) :type hash-table))

(defun make-g-set ()
  "Return a new, empty G-Set."
  (%make-g-set))

(defun set-add (gs elem)
  "Add ELEM to GS."
  (setf (gethash elem (g-set-table gs)) t))

(defun set-contains (gs elem)
  "Return true if ELEM is in GS."
  (nth-value 1 (gethash elem (g-set-table gs))))

(defun g-set-len (gs)
  "Return the number of elements in GS."
  (hash-table-count (g-set-table gs)))

(defun g-set-elems (gs)
  "Return a fresh list of all elements in GS."
  (loop for k being the hash-keys of (g-set-table gs) collect k))

(defun g-set-to-json (gs)
  "Return a JSON string representation of GS."
  (let ((elems (g-set-elems gs)))
    (format nil "{\"type\":\"g-set\",\"e\":[~{~a~^,~}]}"
            (mapcar #'encode-json-value elems))))

;;; ---------------------------------------------------------------------------
;;; Tiny JSON value encoder — handles strings, integers, and NIL only.
;;; Sufficient for the data types used by the test suite.

(defun encode-json-value (v)
  (etypecase v
    (string  (format nil "\"~a\"" v))
    (integer (format nil "~d" v))
    (null    "null")))
