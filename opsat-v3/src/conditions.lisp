(uiop:define-package #:opsat-v3/conditions
    (:use #:cl
          #:opsat-v3/doc))

(in-package #:opsat-v3/conditions)

(defsection @opsat-v3-dev/conditions ()
  (domain-wipeout condition))

(define-condition domain-wipeout (error)
  ())
