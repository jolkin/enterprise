(uiop:define-package #:opsat-v3/test/propagators/boolean-or/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/boolean-or/all)

(def-suite :opsat-v3/propagators/boolean-or :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/boolean-or)

(always-recompile)

(define-propagator-tests boolean-or :value)
