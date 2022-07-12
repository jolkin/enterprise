(uiop:define-package #:opsat-v3/test/propagators/linear-ne/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/linear-ne/all)

(def-suite :opsat-v3/propagators/linear-ne :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/linear-ne)

(always-recompile)

(define-propagator-tests linear-ne :bounds)
