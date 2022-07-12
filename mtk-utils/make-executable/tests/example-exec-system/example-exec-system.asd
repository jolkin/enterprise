(in-package :cl-user)

(asdf:defsystem #:example-exec-system
                :components ((:file "package")
                             (:file "help" :depends-on ("package"))
                             (:file "main" :depends-on ("package" "help"))
                             )
                :depends-on (#:make-executable)
                )
