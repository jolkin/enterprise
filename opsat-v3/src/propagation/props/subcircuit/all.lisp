(uiop:define-package #:opsat-v3/propagation/props/subcircuit/all
    (:use #:cl
          #:alexandria
          #:iterate
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/propagation/props/subcircuit/value))

(in-package :opsat-v3/propagation/props/subcircuit/all)

(defsection @opsat-v3-dev/propagation/props/subcircuit (:title "Subcircuit propagation")
  "This section describes constraint-system's support for the subcircuit
predicate."
  (make-propagator/subcircuit function))

(defvar *subcircuit-propagator-type* :value)

(defun make-propagator/subcircuit (vars sparse-vector-indices
                                   &optional (propagator-type *subcircuit-propagator-type*))
  (ecase propagator-type
    (:value
     (make-subcircuit-value-propagator vars sparse-vector-indices))))
