(uiop:define-package #:rmpl/mop
    (:use #:cl
          #:rmpl/doc)
  (:use-reexport
   #:rmpl/mop/control-program))

(in-package #:rmpl/mop)

(defsection @rmpl-dev/mop (:title "MOP Interfaces")
  "RMPL ties into the Common Lisp Metaobject Protocol to implement some custom
features. This section describes those integrations."
  (@rmpl-dev/mop/control-program section))
