(in-package #:odo/model-api)

(defsection @odo/model-api/objectives/state-plan
    (:title "State plan objective")
  "A `STATE-PLAN-OBJECTIVE` is the convenience wrapper for a state-plan-level
optimization target — the in-memory analogue of the JSON state plan's
``objective`` field.  It packages a direction (`:MIN`/`:MAX`) with an
expression that the solver should minimize or maximize, and is stored on the
``objective`` slot of an ``odo:state-plan``.

The JSON codec (encoder/decoder) reads and writes ``state-plan-objective``
instances; the Kirk planner's ``state-plan-to-csp`` copies the direction and
expression onto the CSP's SETF'able ``objective-goal`` / ``objective-function``
slots, after which opsat's existing optimization machinery handles the rest."
  (odo:state-plan-objective class)
  (odo:make-state-plan-objective function)
  (odo:state-plan-objective-p generic-function)
  (odo:objective-direction generic-function)
  (odo:objective-expression generic-function)
  (odo:objective-goal-keyword function))

(defclass odo:state-plan-objective (odo:object)
  ()
  (:documentation
   "Represents a state-plan-level objective: a direction plus the expression
to optimize."))

(defgeneric odo:state-plan-objective-p (obj)
  (:documentation "Returns T iff OBJ is a state-plan objective.")
  (:method ((obj t)) nil))

(defgeneric odo:objective-direction (objective)
  (:documentation
   "Returns the direction of the objective: either `:MIN` or `:MAX`."))

(defgeneric odo:objective-expression (objective)
  (:documentation
   "Returns the expression the objective optimizes.  May be an Odo
expression, a variable, a function of the assigned CSP, or NIL (for
sentinel objectives such as `minTime` whose function is resolved by the
planner)."))

(defun odo:objective-goal-keyword (objective)
  "Map a `STATE-PLAN-OBJECTIVE` direction (`:MIN`/`:MAX`) onto the CSP-level
goal keyword (`:MINIMIZE`/`:MAXIMIZE`) that ``odo:objective-goal`` expects."
  (ecase (odo:objective-direction objective)
    (:min :minimize)
    (:max :maximize)))

(defun odo:make-state-plan-objective (&key direction function expression)
  "Construct a state-plan objective.

  :DIRECTION  — either `:MIN`/`:MIN`/`:MINIMIZE`/`\"min\"` (downcased
                synonyms accepted) or the `:MAX` family.
  :FUNCTION   — the expression to optimize.  ``:EXPRESSION`` is accepted
                as an alias so callers can use whichever name reads more
                naturally for them.

Use this constructor instead of building a raw plist when populating the
``objective`` slot of an ``odo:state-plan``."
  (let* ((expr (or function expression))
         (dir (normalize-objective-direction direction)))
    (odo:make-instance 'odo:state-plan-objective
                       :direction dir
                       :expression expr)))

(defun normalize-objective-direction (direction)
  "Translate any reasonable spelling of a min/max direction into either
`:MIN` or `:MAX`.  Raises an error on an unrecognised value so typos
fail loudly rather than silently default to one direction."
  (cond
    ((member direction '(:min :minimize) :test #'eq) :min)
    ((member direction '(:max :maximize) :test #'eq) :max)
    ((and (stringp direction) (member direction '("min" "minimize") :test #'string-equal))
     :min)
    ((and (stringp direction) (member direction '("max" "maximize") :test #'string-equal))
     :max)
    (t
     (error "Unrecognized objective direction ~S; expected :MIN or :MAX." direction))))
