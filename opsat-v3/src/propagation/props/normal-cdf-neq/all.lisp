(uiop:define-package #:opsat-v3/propagation/props/normal-cdf-neq/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/normal-cdf-neq/value))

(in-package :opsat-v3/propagation/props/normal-cdf-neq/all)

(defsection @opsat-v3-dev/propagation/props/normal-cdf-neq (:title "Normal-Cdf-Neq propagation")
  "This section describes constraint-system's support for the normal-cdf-neq
predicate."
  (make-propagator/normal-cdf-neq function))

(defvar *normal-cdf-neq-propagator-type* :value)

(defun make-propagator/normal-cdf-neq (mu sigma var right
                                       &optional (propagator-type *normal-cdf-neq-propagator-type*))
  (ecase propagator-type
    (:value
     (make-normal-cdf-neq-value-propagator mu sigma var right))))
