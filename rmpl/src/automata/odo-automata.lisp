(uiop:define-package #:rmpl/automata/odo-automata
    (:use #:cl
          #:anaphora
          #:rmpl/doc)
  (:import-from #:odo))

(in-package #:rmpl/automata/odo-automata)

(defsection @rmpl-dev/automata/odo
    (:title "Odo Integration for Hierarchical Timed Constraint Automata")
  (and-composite-location class)
  (composite-location class)
  (location class)
  (primitive-constraint-location class)
  (primitive-function-location class)
  (primitive-location class)
  (xor-composite-location class)

  (location-default-entry (accessor xor-composite-location))
  (location-default-exit (accessor xor-composite-location))
  (location-incoming-transitions (accessor location))
  (location-locations (accessor composite-location))
  (location-outgoing-transitions (accessor location))
  (location-parent (accessor location))

  (transition-source (accessor transition))
  (transition-guard (accessor transition))
  (transition-branches (accessor transition))

  (add-clock-parameter! generic-function)
  (add-clock-variable! generic-function)
  (add-transition! generic-function))

;; * Locations

(defclass location ()
  ((incoming-transitions
    :initform nil
    :accessor location-incoming-transitions
    :documentation "The `TRANSITION` objects leading into this location.")
   (outgoing-transitions
    :initform nil
    :accessor location-outgoing-transitions
    :reader odo:outgoing-transitions
    :documentation "The `TRANSITION` objects leading out of this
    location.")
   (parent
    :initarg :parent
    :initform nil
    :accessor location-parent
    :documentation "A pointer to the enclosing composite location, or nil if
    this is the top level automaton.")
   (annotations
    :initform nil
    :initarg :annotations
    :accessor location-annotations))
  (:documentation "Base class for Locations in a hierarchical automaton."))

(defmethod odo:annotation ((self location) annotation-name &optional default-value)
  (getf (location-annotations self) annotation-name default-value))

(defmethod (setf odo:annotation) (value (self location) annotation-name &optional default-value)
  (setf (getf (location-annotations self) annotation-name default-value) value))

;; ** Primitive Location

(defclass primitive-location (location)
  ())

(defclass primitive-function-location (location)
  ((function-name
    :initarg :function-name
    :accessor location-function-name)
   (method
    :initarg :method
    :accessor location-method)
   (args
    :initarg :args
    :accessor location-args)))

(defclass primitive-constraint-location (primitive-location)
  ((constraints
    :initarg :constraints
    :accessor location-constraints
    :reader odo:state-constraint-list)))

(defmethod odo:type ((self primitive-location))
  (make-instance 'odo:odo-primitive-location))

(defmethod odo:type ((self primitive-function-location))
  (make-instance 'odo:odo-primitive-automaton))

(defmethod odo:state-constraint-list ((self primitive-location))
  nil)

(defmethod odo:annotation ((self primitive-function-location)
                           (annotation-name (eql :rmpl/primitive-function-method))
                           &optional default-value)
  (declare (ignore default-value))
  (location-method self))

(defmethod odo:annotation ((self primitive-function-location)
                           (annotation-name (eql :rmpl/primitive-function-name))
                           &optional default-value)
  (declare (ignore default-value))
  (location-function-name self))

(defmethod odo:annotation ((self primitive-function-location)
                           (annotation-name (eql :rmpl/primitive-function-args))
                           &optional default-value)
  (declare (ignore default-value))
  (location-args self))

;; ** Composite Location

(defclass composite-location (location)
  ((locations
    :initarg :locations
    :initform nil
    :accessor location-locations
    :documentation "A list of locations contained within this composite
    location. No particular order is guaranteed.")
   (has-slack
    :initform nil
    :accessor has-slack
    :documentation "variable to describe if this composite location has slack between its locations")
   (clocks
    :initform nil
    :reader odo:automaton-clock-variables)
   (clock-parameters
    :initform nil
    :reader odo:automaton-clock-parameters))
  (:documentation "A composite location contains any number of other
  locations."))

(defclass and-composite-location (composite-location)
  ())

(defclass xor-composite-location (composite-location)
  ((default-entry
    :initarg :default-entry
    :accessor location-default-entry)
   (default-exit
    :initarg :default-exit
    :accessor location-default-exit)))

(defmethod odo:type ((obj and-composite-location))
  (make-instance 'odo:odo-hierarchical-automaton-all))

(defmethod odo:type ((obj xor-composite-location))
  (make-instance 'odo:odo-hierarchical-automaton-xor))

;; FIXME? Does not check for duplicates.
(defmethod add-clock-variable! ((obj composite-location) var-or-name)
  (if (odo:odo-state-variable-p var-or-name)
      (progn
        (pushnew var-or-name (slot-value obj 'clocks))
        var-or-name)
      (let ((var (odo:make-state-variable '((real 0)))))
        (pushnew var (slot-value obj 'clocks))
        var)))

;; FIXME? Does not check for duplicates.
(defmethod add-clock-parameter! ((obj composite-location) var-or-name)
  (if (odo:odo-state-variable-p var-or-name)
      (progn
        (pushnew var-or-name (slot-value obj 'clock-parameters))
        var-or-name)
      (let ((var (odo:make-state-variable '((real 0)))))
        (pushnew var (slot-value obj 'clock-parameters))
        var)))

;; * Transitions

(defclass transition ()
  ((source
    :initarg :source
    :reader transition-source
    :reader odo:source
    :documentation "The originating location of the transition.")
   (branches
    :initarg :branches
    :reader transition-branches
    :reader odo:branches
    :documentation "The destinations of the transition.")
   (guard
    :initarg :guard
    :reader transition-guard
    :reader odo:guard
    :documentation "The unevaluated guard for this transition."))
  (:documentation "A transition between locations."))

(defclass branch ()
  ((probability
    :initform 1
    :reader odo:probability)
   (target
    :initarg :target
    :reader odo:target)))

(defgeneric add-transition! (from to &key guard))

(defmethod add-transition! ((from location) (to location)
                            &key guard)
  (aprog1 (make-instance 'transition
                         :source from
                         :branches (list (make-instance 'branch
                                                        :target to))
                         :guard guard)
    (pushnew it (location-outgoing-transitions from))
    (pushnew it (location-incoming-transitions to))))

(defmethod add-transition! ((from location) (tr transition)
                            &key guard)
  (pushnew tr (location-outgoing-transitions from)))
