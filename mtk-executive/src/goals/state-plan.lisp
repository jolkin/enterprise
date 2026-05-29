(in-package #:mtk-executive)

(defsection @mtk-executive-goals-state-plan (:title "State Plan Goals")
  "Goals specified as state plans."

  (state-plan-goal class)
  (state-plan-of (reader state-plan-goal)))

(define-goal-class state-plan-goal ()
  ((%state-plan
    :initarg :state-plan
    :reader state-plan-of))
  (:documentation
   "Describes a time evolved goal as a state plan."))
