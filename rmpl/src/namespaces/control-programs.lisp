(uiop:define-package #:rmpl/namespaces/control-programs
    (:use #:cl
          #:lisp-namespace
          #:rmpl/doc))

(in-package #:rmpl/namespaces/control-programs)

(defsection @rmpl-dev/namespaces/control-programs (:title "Control Program namespace")
  (control-program-boundp function)
  (symbol-control-program function)
  (unbound-control-program condition))

(define-namespace control-program t nil
    "RMPL control programs.")
