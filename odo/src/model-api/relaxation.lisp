(in-package #:odo/model-api)

(defsection @odo/model-api/relaxation (:title "Relaxation")
  "A relaxation is a conjunction of constraint relaxations.

#### Classes ####"
  (odo:relaxation class)
  (odo:relaxation-p generic-function)
  (odo:constraint-relaxation class)
  (odo:constraint-relaxation-p generic-function)
  (odo:continuous-temporal-relaxation class)
  (odo:continuous-temporal-relaxation-p generic-function)
  (odo:constraint-suspension class)
  (odo:constraint-suspension-p generic-function)
  (odo:chance-constraint-relaxation class)
  (odo:chance-constraint-relaxation-p generic-function)
  "#### Properties ####"
  (odo:relaxation-cost generic-function)
  (odo:relaxation-list generic-function)
  (odo:constraint-relaxation-constraint generic-function)
  (odo:constraint-relaxation-bound generic-function)
  (odo:constraint-relaxation-value generic-function))

;; NOTE: Currently, Odo does not provide an implementation for relaxation.

;; NOTE: In the future, we can consider disjunction of relaxations too. For example, a more general relaxation can include a series of infeasible set (such as conflicts), and associate each infeasible set with a set of relaxations such that each relaxation (a conjunction of constraint relaxations) will resolve the conflict. Such a generalized relaxation can be considered as a compiled library of possible relaxations for a specific problem.

;; Relaxation Object

(defclass odo:relaxation (odo:object)
  ()
  (:documentation
   "Class representing an Odo relaxation type.

A relaxation object consists of a conjunction of individual constraint relaxations."))

(defgeneric odo:relaxation-p (relaxation)
  (:documentation
   "Returns T iff `RELAXATION` is an Odo relaxation.")
  (:method ((r t))
    nil))

(defgeneric odo:relaxation-cost (relaxation)
  (:documentation
   "Returns the cost of the relaxation."))

(defgeneric odo:relaxation-list (relaxation)
  (:documentation
   "Returns a list of constraint relaxations from the relaxation object."))


;; Constraint Relaxation Object

(defclass odo:constraint-relaxation (odo:object)
  ()
  (:documentation
   "Class representing an Odo constraint relaxation type.

A constraint relaxation applies to a single constraint."))

(defgeneric odo:constraint-relaxation-p (constraint-relaxation)
  (:documentation
   "Returns T iff `CONSTRAINT-RELAXATION` is an Odo constraint relaxation.")
  (:method ((cr t))
    nil))

(defgeneric odo:constraint-relaxation-constraint (constraint-relaxation)
  (:documentation
   "Returns the Odo constraint being relaxed in the constraint relaxation."))


;; Continuous Temporal Relaxation

(defclass odo:continuous-temporal-relaxation (odo:constraint-relaxation)
  ()
  (:documentation
   "Class representing an Odo continuous temporal relaxation type."))

(defgeneric odo:continuous-temporal-relaxation-p (constraint-relaxation)
  (:documentation
   "Returns T iff `CONSTRAINT-RELAXATION` is an Odo continuous temporal relaxation.")
  (:method ((cr t))
    nil))

(defgeneric odo:constraint-relaxation-bound (constraint-relaxation)
  (:documentation
   "Returns :UB or :LB, representing the bound relaxed in the temporal constraint."))

(defgeneric odo:constraint-relaxation-value (constraint-relaxation)
  (:documentation
   "Returns a real value representing the amount of continuous relaxation applied to the constraint."))


;; Constraint Suspension

(defclass odo:constraint-suspension (odo:constraint-relaxation)
  ()
  (:documentation
   "Class representing an Odo constraint suspension type."))

(defgeneric odo:constraint-suspension-p (odo:constraint-relaxation)
  (:documentation
   "Returns T iff `CONSTRAINT-RELAXATION` is an Odo constraint suspension.")
  (:method ((cr t))
    nil))


;; Chance constraint relaxation

(defclass odo:chance-constraint-relaxation (odo:constraint-relaxation)
  ()
  (:documentation
   "Class representing an Odo chance constraint relaxation type. Should implement
odo:constraint-relaxation-constraint and odo:constraint-relaxation-value."))

(defgeneric odo:chance-constraint-relaxation-p (odo:chance-constraint-relaxation)
  (:documentation
   "Returns T iff `CONSTRAINT-RELAXATION` is an Odo chance constraint relaxation.")
  (:method ((cr t))
    nil))
