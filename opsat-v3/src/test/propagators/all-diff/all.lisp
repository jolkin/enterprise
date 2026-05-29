(uiop:define-package #:opsat-v3/test/propagators/all-diff/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/all-diff/all)

(def-suite :opsat-v3/propagators/all-diff :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/all-diff)

(always-recompile)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-propagator-tests all-diff :value)
  (define-propagator-tests all-diff :domain))
