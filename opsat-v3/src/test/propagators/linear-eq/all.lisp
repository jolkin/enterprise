(uiop:define-package #:opsat-v3/test/propagators/linear-eq/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/linear-eq/all)

(def-suite :opsat-v3/propagators/linear-eq :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/linear-eq)

(always-recompile)

(define-propagator-tests linear-eq :bounds)
