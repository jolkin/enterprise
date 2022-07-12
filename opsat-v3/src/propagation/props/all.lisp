(uiop:define-package #:opsat-v3/propagation/props/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/defs
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/propagation/props/all-diff/all
          #:opsat-v3/propagation/props/all-diff-except/all
          #:opsat-v3/propagation/props/boolean/all
          #:opsat-v3/propagation/props/circuit/all
          #:opsat-v3/propagation/props/subcircuit/all
          #:opsat-v3/propagation/props/inequality/all
          #:opsat-v3/propagation/props/equality/all
          #:opsat-v3/propagation/props/numeric-inequality/all
          #:opsat-v3/propagation/props/element/all
          #:opsat-v3/propagation/props/linear/all
          #:opsat-v3/propagation/props/normal-cdf-eq/all
          #:opsat-v3/propagation/props/normal-cdf-neq/all
          #:opsat-v3/propagation/props/reif/all
          #:opsat-v3/propagation/props/variable-active/all
          #:opsat-v3/propagation/props/variable-inactive/all))

(in-package #:opsat-v3/propagation/props/all)

(defsection @opsat-v3-dev/propagation/props/all (:title "propagators"
                                                        :export-children t)
  "This section describes how to write propagators, as well as which
propagators are implemented.

### Writing Propagators ###"
  (@opsat-v3-dev/propagation/props/defs section)
  "### Propagators ###"
  (@opsat-v3-dev/propagation/props/all-diff section)
  (@opsat-v3-dev/propagation/props/all-diff-except section)
  (@opsat-v3-dev/propagation/props/equality section)
  (@opsat-v3-dev/propagation/props/element section)
  (@opsat-v3-dev/propagation/props/inequality section)
  (@opsat-v3-dev/propagation/props/boolean section)
  (@opsat-v3-dev/propagation/props/circuit section)
  (@opsat-v3-dev/propagation/props/subcircuit section)
  (@opsat-v3-dev/propagation/props/normal-cdf-eq section)
  (@opsat-v3-dev/propagation/props/normal-cdf-neq section)
  (@opsat-v3-dev/propagation/props/reif section)
  (@opsat-v3-dev/propagation/props/numeric-inequality section)
  (@opsat-v3-dev/propagation/props/linear section)
  (@opsat-v3-dev/propagation/props/variable-active section)
  (@opsat-v3-dev/propagation/props/variable-inactive section))
