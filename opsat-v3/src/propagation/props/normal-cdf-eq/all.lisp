(uiop:define-package #:opsat-v3/propagation/props/normal-cdf-eq/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/normal-cdf-eq/value))

(in-package :opsat-v3/propagation/props/normal-cdf-eq/all)

(defsection @opsat-v3-dev/propagation/props/normal-cdf-eq (:title "Normal-Cdf-Eq propagation")
  "This section describes constraint-system's support for the normal-cdf-eq
predicate."
  (make-propagator/normal-cdf-eq function))

(defvar *normal-cdf-eq-propagator-type* :value)

(defun make-propagator/normal-cdf-eq (mu sigma var right
                                      &optional (propagator-type *normal-cdf-eq-propagator-type*))
  (ecase propagator-type
    (:value
     (make-normal-cdf-eq-value-propagator mu sigma var right))))
