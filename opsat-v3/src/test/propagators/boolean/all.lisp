(uiop:define-package #:opsat-v3/test/propagators/boolean/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/boolean/all)

(def-suite :opsat-v3/propagators/boolean :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/boolean)

(always-recompile)

(define-propagator-tests boolean :value)
