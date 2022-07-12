(uiop:define-package #:opsat-v3/test/subsolvers/multiple
    (:use #:cl
          #:opsat-v3
          #:fiveam)
  (:import-from #:odo))

(in-package :opsat-v3/test/subsolvers/multiple)

(def-suite :opsat-v3/subsolvers/multiple :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/multiple)

(test multiple-checkers
  "OpSAT can have only a single type of subsolver for real-valued variables."
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'member :name :x :members '(a b c))))
    (odo:state-space-add! csp x)
    (signals error (make-csp-solver csp
                                    :numeric-solver :ipopt
                                    :temporal-network-solver :stn-consistency))))
