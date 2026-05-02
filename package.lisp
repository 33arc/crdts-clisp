(defpackage #:crdt
  (:use #:cl)
  (:export
   ;; G-Counter
   #:g-counter
   #:make-g-counter
   #:g-counter-inc
   #:g-counter-inc-val
   #:g-counter-count
   #:g-counter-merge

   ;; PN-Counter
   #:pn-counter
   #:make-pn-counter
   #:pn-counter-inc
   #:pn-counter-inc-val
   #:pn-counter-dec
   #:pn-counter-dec-val
   #:pn-counter-count
   #:pn-counter-merge

   ;; G-Set
   #:g-set
   #:make-g-set
   #:set-add
   #:set-contains
   #:g-set-len
   #:g-set-elems
   #:g-set-to-json

   ;; TwoPhase-Set
   #:twophase-set
   #:make-twophase-set
   #:twophase-set-remove
   #:twophase-set-to-json

   ;; LWW-E-Set
   #:lww-set
   #:+bias-add+
   #:+bias-remove+
   #:no-such-bias
   #:make-lww-set
   #:make-lww-set-with-bias
   #:lww-set-add
   #:lww-set-remove
   #:lww-set-contains
   #:lww-set-merge
   #:lww-set-to-json

   ;; OR-Set
   #:or-set
   #:make-or-set
   #:or-set-add
   #:or-set-remove
   #:or-set-contains
   #:or-set-merge))
