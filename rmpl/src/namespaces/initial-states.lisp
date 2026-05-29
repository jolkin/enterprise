(uiop:define-package #:rmpl/namespaces/initial-states
    (:use #:cl
          #:lisp-namespace
          #:rmpl/doc))

(in-package #:rmpl/namespaces/initial-states)

(defsection @rmpl-dev/namespaces/initial-states (:title "Initial state namespace")
  (initial-state-boundp function)
  (symbol-initial-state function)
  (unbound-initial-state condition))

(define-namespace initial-state t nil
    "RMPL initial states.")
