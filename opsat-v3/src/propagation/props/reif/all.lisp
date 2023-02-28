(uiop:define-package #:opsat-v3/propagation/props/reif/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/reif/boolean
          #:opsat-v3/propagation/props/reif/circuit
          #:opsat-v3/propagation/props/reif/subcircuit
          #:opsat-v3/propagation/props/reif/equality
          #:opsat-v3/propagation/props/reif/element
          #:opsat-v3/propagation/props/reif/linear
          #:opsat-v3/propagation/props/reif/inequality
          #:opsat-v3/propagation/props/reif/simple-temporal
          #:opsat-v3/propagation/props/reif/probabilistic-duration
          #:opsat-v3/propagation/props/reif/numeric-inequality
          #:opsat-v3/propagation/props/reif/normal-cdf-eq
          #:opsat-v3/propagation/props/reif/normal-cdf-neq
          #:opsat-v3/propagation/props/reif/full-reif
          #:opsat-v3/propagation/props/reif/half-reif
          #:opsat-v3/propagation/props/reif/flah-reif
          #:opsat-v3/propagation/props/reif/variable-active))

(in-package #:opsat-v3/propagation/props/reif/all)

(defsection @opsat-v3-dev/propagation/props/reif (:title "Reifs"
                                                         :export-children t)
  (@opsat-v3-dev/propagation/props/reif/full-reif section)
  (@opsat-v3-dev/propagation/props/reif/half-reif section)
  (@opsat-v3-dev/propagation/props/reif/flah-reif section)
  (@opsat-v3-dev/propagation/props/reif/equality section)
  (@opsat-v3-dev/propagation/props/reif/inequality section)
  (@opsat-v3-dev/propagation/props/reif/simple-temporal section)
  (@opsat-v3-dev/propagation/props/reif/probabilistic-duration section)
  (@opsat-v3-dev/propagation/props/reif/numeric-inequality section)
  (@opsat-v3-dev/propagation/props/reif/boolean section)
  (@opsat-v3-dev/propagation/props/reif/circuit section)
  (@opsat-v3-dev/propagation/props/reif/linear section)
  (@opsat-v3-dev/propagation/props/reif/subcircuit section)
  (@opsat-v3-dev/propagation/props/reif/element section)
  (@opsat-v3-dev/propagation/props/reif/normal-cdf-eq section)
  (@opsat-v3-dev/propagation/props/reif/normal-cdf-neq section)
  (@opsat-v3-dev/propagation/props/reif/variable-active section))
