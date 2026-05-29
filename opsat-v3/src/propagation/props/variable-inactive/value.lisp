(uiop:define-package #:opsat-v3/propagation/props/variable-inactive/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo))

(in-package :opsat-v3/propagation/props/variable-inactive/value)

(defsection @opsat-v3-dev/propagation/props/variable-inactive/value
    (:title "Variable inactive propagator")
  (make-variable-inactive-propagator/value function))



(defun make-variable-inactive-propagator/value (variable)
  (assert! variable :active nil)
  nil)
