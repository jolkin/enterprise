(uiop:define-package #:opsat-v3/propagation/props/circuit/all
    (:use #:cl
          #:alexandria
          #:iterate
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/propagation/props/circuit/value))

(in-package :opsat-v3/propagation/props/circuit/all)

(defsection @opsat-v3-dev/propagation/props/circuit (:title "Circuit propagation")
  "This section describes constraint-system's support for the circuit
predicate."
  (make-propagator/circuit function))

(defvar *circuit-propagator-type* :value)

(defun make-propagator/circuit (vars sparse-vector-indices
                                &optional (propagator-type *circuit-propagator-type*))
  (if sparse-vector-indices
      (iter
        (for var :in-sequence vars)
        (for idx :in-sequence sparse-vector-indices)
        (assert! var :/= idx))
      (progn
        (iter
          (for var :in-sequence vars)
          (for idx :upfrom 0)
          (assert! var :/= idx))
        (setf sparse-vector-indices (coerce (iota (length vars)) 'vector))))
  (ecase propagator-type
    (:value
     (make-circuit-value-propagator vars sparse-vector-indices))))
