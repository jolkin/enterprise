(uiop:define-package #:opsat-v3/test/propagators/all-diff-except/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/all-diff-except/all)

(def-suite :opsat-v3/propagators/all-diff-except :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/all-diff-except)

(always-recompile)

(define-propagator-tests all-diff-except :value)
