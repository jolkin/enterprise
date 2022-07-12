(uiop:define-package #:opsat-v3/propagation/props/variable-active/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/variable-active/value))

(in-package #:opsat-v3/propagation/props/variable-active/all)

(defsection @opsat-v3-dev/propagation/props/variable-active
    (:title "Variable active propagation")
  (make-propagator/variable-active function))

(defvar *variable-active-propagator-type* :value)

(defun make-propagator/variable-active (variable
                                        &optional (propagator-type *variable-active-propagator-type*))

  (ecase propagator-type
    (:value
     (make-variable-active-propagator/value variable))))
