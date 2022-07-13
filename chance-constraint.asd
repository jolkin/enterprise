(defsystem "chance-constraint"
  :version "0.1.0"
  :pathname "chance-constraint"
  :components ((:file "package")
               (:file "chance-constraint" :depends-on ("package"))))
