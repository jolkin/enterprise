(uiop:define-package #:opsat-v3/test/propagators/circuit/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/circuit/all)

(def-suite :opsat-v3/propagators/circuit :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/circuit)

(always-recompile)

(define-propagator-tests circuit :value)
