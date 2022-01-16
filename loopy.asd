(defsystem "loopy"
  :description "hej"
  :depends-on ("alexandria" "arrows" "osicat" "iterate" "queues")
  :serial t
  :components ((:file "non-block-io")
               (:file "log")
               (:file "data-list")
               (:file "loopy")
               (:file "actor")))
