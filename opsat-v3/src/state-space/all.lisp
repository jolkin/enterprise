(uiop:define-package #:opsat-v3/state-space/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/all
          #:opsat-v3/state-space/defs
          #:opsat-v3/state-space/copying/all)
  (:reexport #:opsat-v3/state-space/defs))

(in-package #:opsat-v3/state-space/all)

(defsection @opsat-v3-dev/state-space (:title "State Space")
  "This section describes OPSAT-V3' state-space representations."
  (@opsat-v3-dev/state-space/vars section)
  (@opsat-v3-dev/state-space/defs section)
  (@opsat-v3-dev/state-space/copying section))
