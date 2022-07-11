(uiop:define-package #:rmpl/mop/implicit-state-var-evaluation-time
    (:use #:cl
          #:rmpl/doc)
  (:import-from #:c2mop)
  (:import-from #:odo))

(in-package #:rmpl/mop/implicit-state-var-evaluation-time)

(defsection @rmpl/mop/implicit-state-var-evaluation-time ()
  (implicit-state-var-evaluation-mixin class)
  (*implicit-state-var-evaluation-time* variable))

;; * Implicit state var evaluation

(defvar *implicit-state-var-evaluation-time* nil)

(defclass implicit-state-var-evaluation-mixin ()
  ()
  (:documentation
   "A mixin that, when added to a metaclass, turns all slot reads of state
variables into an Odo expression denoting the evaluation of the state variable
at time ~*implicit-state-var-evaluation-time*~ (if set).

TODO: We need to decide if we want this to work on ~SLOT-VALUE~ or not. ET
leans toward yes, which means this should be fine."))

(defmethod c2mop:slot-value-using-class ((class implicit-state-var-evaluation-mixin)
                                         self slotd)
  (let ((next-value (call-next-method)))
    (if (and *implicit-state-var-evaluation-time* (odo:odo-state-variable-p next-value))
        (odo:@ next-value *implicit-state-var-evaluation-time*)
        next-value)))
