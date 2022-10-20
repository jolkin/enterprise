(in-package #:mtk-executive)

(defsection @mtk-executive-exogenous-plans-rmpl (:title "RMPL Exogenous Goals")
  "Exogenous plans specified as RMPL initial state."

  (rmpl-initial-state class)
  (initial-state-of (reader rmpl-initial-state)))

(define-exogenous-plan-class rmpl-initial-state ()
  ((env
    :initarg :env)
   (initial-state
    :initarg :initial-state
    :reader initial-state-of
    :documentation
    "The initial state of the RMPL program.")))
