(uiop:define-package #:opsat-v3/propagation/props/inequality/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/inequality/value))

(in-package #:opsat-v3/propagation/props/inequality/all)

(defsection @opsat-v3-dev/propagation/props/inequality (:title "Inequality propagation")
  "This section describes constraint-system's support for the inequality
predicate."
  (make-propagator/inequality function))

(defvar *inequality-propagator-type* :value)

(defun make-propagator/inequality (left right
                                   &optional (propagator-type *inequality-propagator-type*))
  (ecase propagator-type
    (:value
     (make-inequality-propagator/value left right))))
