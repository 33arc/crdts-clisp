(in-package #:crdt)

;;; OR-Set — Observed-Remove Set.
;;;
;;; Each Add stamps the element with a unique tag (UUID).  The element
;;; is present if at least one of its tags has not been removed.
;;; Remove copies all current tags for the element into the remove-map,
;;; so subsequent adds (with new tags) will survive a removal.

(defstruct (or-set (:constructor %make-or-set))
  "Observed-Remove Set.  Additions carry unique tags; removal
   observes exactly the tags that were present at removal time."
  ;; add-map : element → hash-set of UUID strings
  (add-map (make-hash-table :test #'equal) :type hash-table)
  ;; rm-map  : element → hash-set of UUID strings
  (rm-map  (make-hash-table :test #'equal) :type hash-table))

(defun make-or-set ()
  "Return a new, empty OR-Set."
  (%make-or-set))

(defun %ensure-tag-set (table key)
  "Return (or create) the inner hash-table for KEY in TABLE."
  (or (gethash key table)
      (setf (gethash key table)
            (make-hash-table :test #'equal))))

(defun or-set-add (os value)
  "Add VALUE to OS with a fresh unique tag."
  (let ((tags (%ensure-tag-set (or-set-add-map os) value)))
    (setf (gethash (generate-uuid) tags) t)))

(defun or-set-remove (os value)
  "Remove VALUE from OS by copying all its current add-tags into the remove-map."
  (let ((rm-tags (%ensure-tag-set (or-set-rm-map os) value))
        (add-tags (gethash value (or-set-add-map os))))
    (when add-tags
      (maphash (lambda (uid _) (declare (ignore _))
                 (setf (gethash uid rm-tags) t))
               add-tags))))

(defun or-set-contains (os value)
  "Return true if VALUE has at least one add-tag not in the remove-map."
  (let ((add-tags (gethash value (or-set-add-map os))))
    (unless add-tags (return-from or-set-contains nil))
    (let ((rm-tags (gethash value (or-set-rm-map os))))
      (if (null rm-tags)
          t
          (block scan
            (maphash (lambda (uid _) (declare (ignore _))
                       (unless (gethash uid rm-tags)
                         (return-from scan t)))
                     add-tags)
            nil)))))

(defun %merge-tag-maps (dest src)
  "Union the inner tag sets from SRC into DEST."
  (maphash
   (lambda (value src-tags)
     (let ((dest-tags (%ensure-tag-set dest value)))
       (maphash (lambda (uid _) (declare (ignore _))
                  (setf (gethash uid dest-tags) t))
                src-tags)))
   src))

(defun or-set-merge (os other)
  "Merge OTHER into OS in-place."
  (%merge-tag-maps (or-set-add-map os) (or-set-add-map other))
  (%merge-tag-maps (or-set-rm-map  os) (or-set-rm-map  other)))
