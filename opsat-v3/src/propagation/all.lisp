(uiop:define-package #:opsat-v3/propagation/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/xvectors
          #:opsat-v3/propagation/props/all))

(in-package #:opsat-v3/propagation/all)

(defsection @opsat-v3-dev/propagation/all (:title "Propagation"
                                           :export-children t)
  (@opsat-v3-dev/propagation/props/all section)
  (@opsat-v3-dev/propagation/xvectors section))
