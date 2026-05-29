(in-package #:odo/impl)

(defclass odo-ref-impl/objective/state-plan ()
  ())

(defclass %state-plan-objective ()
  ((direction
    :initarg :direction
    :reader direction
    :documentation
    "Either :MIN or :MAX.  Translated to :MINIMIZE / :MAXIMIZE on the
CSP via ``ODO:OBJECTIVE-GOAL-KEYWORD`` when the planner copies this
objective onto a CSP.")
   (expression
    :initarg :expression
    :initform nil
    :reader expression
    :documentation
    "The expression the solver should optimize.  May be a variable, an
Odo application expression, a function-of-CSP, or NIL (e.g. for the
``:MIN-TIME`` sentinel, where the planner is expected to resolve the
makespan expression at translation time).")))

(defmethod odo-impl/make-instance ((type odo:state-plan-objective)
                                   (impl odo-ref-impl/objective/state-plan)
                                   &key direction expression)
  (make-instance '%state-plan-objective
                 :direction direction
                 :expression expression))

(defmethod odo:type ((self %state-plan-objective))
  (make-instance 'odo:state-plan-objective))

(defmethod odo:state-plan-objective-p ((self %state-plan-objective)) t)

(defmethod odo:objective-direction ((self %state-plan-objective))
  (direction self))

(defmethod odo:objective-expression ((self %state-plan-objective))
  (expression self))

;; Allow round-tripping through ODO:COPY without losing the objective.
(defmethod odo:copy-by-type (obj (type odo:state-plan-objective) &key context)
  (odo:make-state-plan-objective
   :direction (odo:objective-direction obj)
   :function (alex:when-let ((expr (odo:objective-expression obj)))
               (if (odo:expression-p expr)
                   (odo:copy expr :context context)
                   expr))))
