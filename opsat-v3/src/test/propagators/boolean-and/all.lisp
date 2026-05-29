(uiop:define-package #:opsat-v3/test/propagators/boolean-and/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/boolean-and/all)

(def-suite :opsat-v3/propagators/boolean-and :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/boolean-and)

(always-recompile)

(define-propagator-tests boolean-and :value)
