(uiop:define-package #:opsat-v3/propagation/props/variable-inactive/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/variable-inactive/value))

(in-package #:opsat-v3/propagation/props/variable-inactive/all)

(defsection @opsat-v3-dev/propagation/props/variable-inactive
    (:title "Variable inactive propagation")
  (make-propagator/variable-inactive function))

(defvar *variable-inactive-propagator-type* :value)

(defun make-propagator/variable-inactive (variable
                                          &optional (propagator-type *variable-inactive-propagator-type*))

  (ecase propagator-type
    (:value
     (make-variable-inactive-propagator/value variable))))
