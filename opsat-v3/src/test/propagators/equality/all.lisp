(uiop:define-package #:opsat-v3/test/propagators/equality/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/equality/all)

(def-suite :opsat-v3/propagators/equality :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/equality)

(always-recompile)

(define-propagator-tests equality :value)
