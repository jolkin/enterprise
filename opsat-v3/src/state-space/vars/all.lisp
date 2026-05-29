(uiop:define-package #:opsat-v3/state-space/vars/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/state-space/vars/int
          #:opsat-v3/state-space/vars/bool
          #:opsat-v3/state-space/vars/real))

(in-package #:opsat-v3/state-space/vars/all)

(defsection @opsat-v3-dev/state-space/vars (:title "Variables"
                                                :export-children t)
  "This section describes the implementation of variables available in
OPSAT-V3."
  (@opsat-v3-dev/state-space/vars/defs section)
  (@opsat-v3-dev/state-space/vars/int section)
  (@opsat-v3-dev/state-space/vars/bool section)
  (@opsat-v3-dev/state-space/vars/real section))
