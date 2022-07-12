(uiop:define-package #:opsat-v3/test/propagators/lt/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/lt/all)

(def-suite :opsat-v3/propagators/lt :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/lt)

(always-recompile)

(define-propagator-tests lt :bound)
