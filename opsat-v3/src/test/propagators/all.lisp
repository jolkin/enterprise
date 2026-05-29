(uiop:define-package #:opsat-v3/test/propagators/all
    (:use #:cl
          #:opsat-v3/test/propagators/all-diff/all
          #:opsat-v3/test/propagators/all-diff-except/all
          #:opsat-v3/test/propagators/boolean/all
          #:opsat-v3/test/propagators/boolean-and/all
          #:opsat-v3/test/propagators/boolean-or/all
          #:opsat-v3/test/propagators/circuit/all
          #:opsat-v3/test/propagators/element/all
          #:opsat-v3/test/propagators/equality/all
          #:opsat-v3/test/propagators/half-reif/all
          #:opsat-v3/test/propagators/itc/all
          #:opsat-v3/test/propagators/le/all
          #:opsat-v3/test/propagators/lt/all
          #:opsat-v3/test/propagators/linear-eq/all
          #:opsat-v3/test/propagators/linear-gt/all
          #:opsat-v3/test/propagators/linear-ne/all
          #:opsat-v3/test/propagators/normal-cdf-eq/all
          #:opsat-v3/test/propagators/subcircuit/all))

(in-package #:opsat-v3/test/propagators/all)
