(uiop:define-package #:opsat-v3/test/propagators/le/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/le/all)

(def-suite :opsat-v3/propagators/le :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/le)

(always-recompile)

(define-propagator-tests le :bound)
