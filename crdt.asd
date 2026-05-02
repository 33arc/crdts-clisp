(defsystem "crdt"
  :description "Convergent and Commutative Replicated Data Types"
  :version "1.0.0"
  :license "MIT"
  :components ((:file "package")
               (:file "g-counter"   :depends-on ("package"))
               (:file "pn-counter"  :depends-on ("package" "g-counter"))
               (:file "g-set"       :depends-on ("package"))
               (:file "twophase-set" :depends-on ("package" "g-set"))
               (:file "lww-e-set"   :depends-on ("package"))
               (:file "or-set"      :depends-on ("package"))))
