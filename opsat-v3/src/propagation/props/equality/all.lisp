(uiop:define-package #:opsat-v3/propagation/props/equality/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/equality/value))

(in-package #:opsat-v3/propagation/props/equality/all)

(defsection @opsat-v3-dev/propagation/props/equality (:title "Equality propagation")
  "This section describes constraint-system's support for the equality
predicate."
  (make-propagator/equality function))

(defvar *equality-propagator-type* :value)

(defun make-propagator/equality (left right
                                 &optional (propagator-type *equality-propagator-type*))

  (ecase propagator-type
    (:value
     (make-equality-propagator/value left right))))
