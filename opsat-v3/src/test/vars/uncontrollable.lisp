(uiop:define-package #:opsat-v3/test/vars/uncontrollable
    (:use #:cl
          #:opsat-v3
          #:fiveam)
  (:import-from #:odo))

(in-package :opsat-v3/test/vars/uncontrollable)

(def-suite :opsat-v3/vars/uncontrollable :in :opsat-v3)
(in-suite :opsat-v3/vars/uncontrollable)

(test single-uncontrollable-var
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'member :name :x :uncontrollable-p t
                                  :members '(a b c))))
    (odo:state-space-add! csp x)
    (signals error (make-csp-solver csp))))

(test uncontrollable-and-controllable-vars
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'member :name :x
                                  :members '(a b c)))
        (y (odo:make-variable 'member :name :y :uncontrollable-p t
                                  :members '(a b c))))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (signals error (make-csp-solver csp))))

(test uncontrollable-conditional-var
  (let ((csp (odo:make-csp))
        (x (odo:make-conditional-variable 'member :name :x :uncontrollable-p t
                                              :members '(a b c))))
    (odo:state-space-add! csp x)
    (signals error (make-csp-solver csp))))
