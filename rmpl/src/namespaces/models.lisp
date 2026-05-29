(uiop:define-package #:rmpl/namespaces/models
    (:use #:cl
          #:lisp-namespace
          #:rmpl/doc)
  )

(in-package #:rmpl/namespaces/models)

(defsection @rmpl-dev/namespaces/models (:title "Model namespace")
  (models-boundp function)
  (symbol-model function)
  (unbound-model condition))

(define-namespace model t nil
  "RMPL models")
