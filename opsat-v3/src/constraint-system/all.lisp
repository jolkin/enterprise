(uiop:define-package #:opsat-v3/constraint-system/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/constraint-system/defs
          #:opsat-v3/constraint-system/simple-propagation))

(in-package #:opsat-v3/constraint-system/all)

(defsection @opsat-v3/constraint-system (:title "OPSAT-V3 Constraint System"
                                         :export-children t)
  "A constraint system specifies how to perform logical inference and
consistency checking."
  (@opsat-v3/constraint-system/simple-propagation section))
