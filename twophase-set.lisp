(in-package #:crdt)

;;; 2P-Set — Two-Phase Set.  Elements may be added and removed, but
;;; once removed they cannot be re-added.  Internally two G-Sets are
;;; maintained: one for additions, one for removals.  An element is
;;; considered present only if it is in the add-set and NOT in the
;;; remove-set.

(defstruct (twophase-set (:constructor %make-twophase-set))
  "Two-phase set: elements can be added once and removed once."
  (add-set (make-g-set) :type g-set)
  (rm-set  (make-g-set) :type g-set))

(defun make-twophase-set ()
  "Return a new, empty 2P-Set."
  (%make-twophase-set))

;;; Re-use the generic set-add / set-contains names but specialise via
;;; argument type.  In Go these were methods; in CL we provide thin
;;; wrappers that forward to the right g-set slot.

(defun twophase-set-add (tp elem)
  "Add ELEM to the 2P-Set TP."
  (set-add (twophase-set-add-set tp) elem))

(defun twophase-set-remove (tp elem)
  "Mark ELEM as removed in TP."
  (set-add (twophase-set-rm-set tp) elem))

(defun twophase-set-contains (tp elem)
  "Return true if ELEM is in TP (added and not removed)."
  (and (set-contains (twophase-set-add-set tp) elem)
       (not (set-contains (twophase-set-rm-set tp) elem))))

(defun twophase-set-to-json (tp)
  "Return a JSON string representation of TP."
  (let ((adds (g-set-elems (twophase-set-add-set tp)))
        (rms  (g-set-elems (twophase-set-rm-set  tp))))
    (format nil "{\"type\":\"2p-set\",\"a\":[~{~a~^,~}],\"r\":[~{~a~^,~}]}"
            (mapcar #'encode-json-value adds)
            (mapcar #'encode-json-value rms))))
