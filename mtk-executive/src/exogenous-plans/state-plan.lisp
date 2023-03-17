(in-package #:mtk-executive)

(defsection @mtk-executive-exogenous-plans-state-plan (:title "State Plan Exogenous Plans")
  "Exogenous plans specified as state plans."

  (state-plan-exogenous-plan class)
  (state-plan-of (reader exogenous-state-plan)))

(define-exogenous-plan-class exogenous-state-plan ()
  ((%state-plan
    :initarg :state-plan
    :reader state-plan-of))
  (:documentation
   "Describes a time evolved exogenous-plan as a state plan."))
