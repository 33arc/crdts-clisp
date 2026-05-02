(in-package #:crdt)

;;; G-Counter — a grow-only counter backed by a hash-table that maps
;;; replica identity (a UUID string) to its local increment value.
;;; The merge operation takes the per-replica maximum, preserving
;;; idempotency across repeated merges.

(defstruct (g-counter (:constructor %make-g-counter))
  "Grow-only counter.  Each replica owns one UUID identity and
   accumulates increments locally; Merge combines replicas by taking
   the max of each entry."
  (ident   (generate-uuid) :type string :read-only t)
  (counter (make-hash-table :test #'equal) :type hash-table))

(defun make-g-counter ()
  "Return a new G-Counter with a freshly generated replica identity."
  (%make-g-counter))

;;; UUID generation — a simple RFC-4122 version 4 UUID using the
;;; standard random number generator.  We do not pull in a library so
;;; the file is self-contained.

(defun generate-uuid ()
  "Return a random version-4 UUID string."
  (format nil "~8,'0x-~4,'0x-4~3,'0x-~4,'0x-~12,'0x"
          (random #x100000000)
          (random #x10000)
          (random #x1000)
          (logior #x8000 (random #x4000))
          (random #x1000000000000)))

(defun g-counter-inc (gc)
  "Increment GC by 1."
  (g-counter-inc-val gc 1))

(defun g-counter-inc-val (gc delta)
  "Increment GC by DELTA (must be >= 0)."
  (check-type gc g-counter)
  (when (< delta 0)
    (error "cannot decrement a g-counter"))
  (let ((tbl (g-counter-counter gc))
        (id  (g-counter-ident gc)))
    (setf (gethash id tbl) (+ (gethash id tbl 0) delta))))

(defun g-counter-count (gc)
  "Return the total count across all replicas."
  (let ((total 0))
    (maphash (lambda (k v) (declare (ignore k)) (incf total v))
             (g-counter-counter gc))
    total))

(defun g-counter-merge (gc other)
  "Merge OTHER into GC in-place, taking the per-replica maximum."
  (maphash
   (lambda (id val)
     (let ((current (gethash id (g-counter-counter gc) 0)))
       (when (< current val)
         (setf (gethash id (g-counter-counter gc)) val))))
   (g-counter-counter other)))
