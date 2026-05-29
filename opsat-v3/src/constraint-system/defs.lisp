(uiop:define-package #:opsat-v3/constraint-system/defs
    (:use #:cl
          #:opsat-v3/log
          #:opsat-v3/doc))

(in-package #:opsat-v3/constraint-system/defs)

(defsection @opsat-v3-dev/constraint-system/defs
    (:title "constraint system defs")
  (init-constraint-system generic-function)
  (subscribe! generic-function)
  (ensure-subscription! generic-function)
  (constraint-system/replace-propagator! generic-function)
  (constraint-system/update-propagator-pointer! generic-function)
  (constraint-system/add-new-variable! generic-function)
  (constraint-system/propagator-list generic-function)
  (cs/propagate! generic-function)
  (post-propagator! generic-function)
  (*active-constraint-system* variable)
  (*active-state-space* variable))

(defvar *active-constraint-system* nil)
(defvar *active-state-space* nil)

(defgeneric init-constraint-system (constraint-system-desc state-space
                                    canonical-csp var-map-fun))

(defgeneric subscribe! (constraint-system variable propagator condition))

(defgeneric ensure-subscription! (constraint-system variable propagator condition))

(defgeneric constraint-system/replace-propagator! (constraint-system state-space old-prop new-prop))

(defgeneric constraint-system/update-propagator-pointer! (cs index new-prop))

(defgeneric constraint-system/add-new-variable! (cs var))

(defgeneric constraint-system/propagator-list (cs))

(defgeneric cs/propagate! (cs state-space))

(defgeneric post-propagator! (cs state-space propagator))
