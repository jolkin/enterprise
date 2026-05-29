(uiop:define-package #:opsat-v3/propagation/props/boolean/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/boolean/value))

(in-package :opsat-v3/propagation/props/boolean/all)

(defsection @opsat-v3-dev/propagation/props/boolean (:title "Boolean propagation")
  "This section describes constraint-system's support for boolean
predicates."
  (make-propagator/boolean function)
  (make-propagator/boolean-or function)
  (make-propagator/boolean-and function))

(defvar *boolean-propagator-type* :value)

(defun make-propagator/boolean (variable negated)
  (make-boolean-value-propagator variable negated))

(defvar *boolean-or-propagator-type* :value)

(defun make-propagator/boolean-or (positive negative
                                   &optional (propagator-type *boolean-or-propagator-type*))
  (ecase propagator-type
    (:value
     (make-boolean-or-value-propagator positive negative))))

(defvar *boolean-and-propagator-type* :value)

(defun make-propagator/boolean-and (positive negative
                                    &optional (propagator-type *boolean-and-propagator-type*))
  (ecase propagator-type
    (:value
     (make-boolean-and-value-propagator positive negative))))
