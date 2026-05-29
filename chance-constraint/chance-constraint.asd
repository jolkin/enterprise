(defsystem "chance-constraint"
  :version "0.1.0"
  :components ((:file "package")
               (:file "chance-constraint" :depends-on ("package"))))
