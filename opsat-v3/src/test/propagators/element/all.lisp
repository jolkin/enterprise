(uiop:define-package #:opsat-v3/test/propagators/element/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/element/all)

(def-suite :opsat-v3/propagators/element :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/element)

(always-recompile)

(define-propagator-tests element :value)
