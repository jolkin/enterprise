(uiop:define-package #:opsat-v3/propagation/props/element/all
    (:use #:cl
          #:alexandria
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/element/value))

(in-package :opsat-v3/propagation/props/element/all)

(defsection @opsat-v3-dev/propagation/props/element (:title "Element propagation")
  "This section describes constraint-system's support for the element
predicate."
  (make-propagator/element function))

(defvar *element-propagator-type* :value)

(defun make-propagator/element (elements index value sparse-vector-indices
                                &optional (propagator-type *element-propagator-type*))
  (ecase propagator-type
    (:value
     (make-element-value-propagator (coerce elements 'vector)
                                    index value
                                    (if sparse-vector-indices
                                        (coerce sparse-vector-indices 'vector)
                                        (coerce (iota (length elements)) 'vector))))))
