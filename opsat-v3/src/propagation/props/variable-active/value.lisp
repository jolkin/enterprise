(uiop:define-package #:opsat-v3/propagation/props/variable-active/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo))

(in-package :opsat-v3/propagation/props/variable-active/value)

(defsection @opsat-v3-dev/propagation/props/variable-active/value
    (:title "Variable active propagator")
  (make-variable-active-propagator/value function))



(defun make-variable-active-propagator/value (variable)
  (assert! variable :active t)
  nil)
