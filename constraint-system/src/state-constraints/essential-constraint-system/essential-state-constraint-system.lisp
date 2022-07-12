;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.


(in-package :CS)

;;; For ALL Files in System:

;;; To Do:
;;; o Merge constraint-system state-space and variable classes
;;;   with cangen/CONFLICT-STORE,TMS and ISAT's variable and state-space classes.
;;;   - Both conditional and unconditional.

;;; o Make systematic use of make-instance or constraint-system creator functions.
;;;   - Replace specialized define- methods.

;;; o Separate model/problem objects from inference objects,
;;;   similar to Cangen.

;;; o Error Checking upon Input:
;;;   - Perform error checking for well-formed inputs,
;;;     when creating all constraint-system elements.
;;;   - Establish standardized methods and naming throughout.

;;; o Debug Trace Messages:
;;;  - Rework trace messages to provide simple, useful descriptions.
;;;  - Update tracing to the current debugging system.

;;; o Generalize Printing:
;;;   - Ensure that all classes have a well designed print-object method.
;;;   - Ensure that all classes have a well designed method for
;;;     printing simply (proposition-decription, other names...)
;;;     and that there is a consistent naming.

;;; o Use Consistent Naming Conventions:
;;;   - Add '!' to imperative interface methods.
;;;    - Use naming for find- and get- that is consistent with
;;;       ISAT, CanGen and other systems.


;;; ***********************************************************************
;;;
;;;                Essential State Constraint System Objects
;;;
;;; ***********************************************************************

;;;   Extends a constraint system to have an associated state-space.

;;;   An essential state constraint system <S,C> is a pair
;;;   - state space S
;;;   - state constraints C over S.

;;;   Essential-state-constraint-system is minimal.
;;;   It ensures that a state-space of the specified type is created for each
;;;   essential-state-constraint-system, and can be accessed,
;;;   but makes no committment to the methods supported by state space.

;;; Fix:
;;; o  essential-state-constraint-system -> cs-essential-state-constraint-system
;;; o  essential-constraint-system -> cs-essential-constraint-system
(defclass essential-state-constraint-system (essential-constraint-system)

  ((state-space-type
    :allocation :class
    :initform  +cs-essential-state-space+
    ;; :reader cs-state-space-type
    :documentation "Specifies the class to be used to
                    instantiate the state space.")

   (state-space
    :initarg :variable-descriptions
    :reader cs-state-space
    :documentation "Object denoting variables and their domains
                    for constraint-system.")

   (candidate-state
    :accessor candidate-state
    :initform (new-candidate-state)
    :documentation "Maps variables to variable-state objects.
                    The candidate-state captures the current and previous assignment to each variable.
                    The candidate-state is implemented as a hash table that maps each variable to a variable state.
                    The variable-state specifies the previous state and current
                    state assignment for that variable."))

  (:documentation "A state constraint-system object that contains
                   constraints over a set of state variables.
                   The types of the variables are not specified."))

(defmacro cs-variable-ht (constraint-system)
  "=> hash-table.
   Returns object representing the VARIABLE-NAME/VARIABLE-OBJECT
   symbol table for CONSTRAINT-SYSTEM.
   + CONSTRAINT-SYSTEM is an ESSENTIAL-STATE-CONSTRAINT-SYSTEM object.
   May be used in a setf."
  `(cs-ss-variable-ht (cs-state-space ,constraint-system)))

(defmacro find-cs-variable (constraint-system variable-name)
  "=> state-variable object.
   Returns object representing STATE-VARIABLE-NAME for CONSTRAINT-SYSTEM,
   where state variables have finite domains.
   If STATE-VARIABLE-NAME is not defined in CONSTRAINT-SYSTEM, returns NIL.

   + CONSTRAINT-SYSTEM is a STATE-CONSTRAINT-SYSTEM object.
   + STATE-VARIABLE-NAME is an sexpression, naming a state variable
     of CONSTRAINT-SYSTEM."
  `(find-cs-ss-variable (cs-state-space ,constraint-system) ,variable-name))

(defmacro find-cs-assignment (constraint-system variable-name value)
  "=> state-variable-assignment object.
   Returns object representing <VARIABLE-NAME,VALUE> assignment
   in CONSTRAINT-SYSTEM.
   If assignment is not defined in CONSTRAINT-SYSTEM, then returns NIL.
   + CONSTRAINT-SYSTEM is a STATE-CONSTRAINT-SYSTEM object.
   + VARIABLE-NAME is an sexpression naming a state variable
     of CONSTRAINT-SYSTEM.
   + VALUE is an sexpression naming a value in VARIABLE-NAME's domain."

  `(find-cs-ss-assignment (cs-state-space ,constraint-system) ,variable-name ,value))

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Creating and Initializing an Essential State Constraint System Object
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod initialize-instance
    :after ((constraint-system essential-state-constraint-system) &key &allow-other-keys)

  "=> Called for effect.

   Sets up a state constraint system.  Actions include:

   + Creating the state-space that constraints range over.
     Typically a set of variables and their domain."

  ;; Add to constraint-system a state-space, which contains constraint system's
  ;; variables and their corresponding domains.
  (cs-setup-state-space! constraint-system)

  T)

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Adding a State Space to a State Constraint System
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric cs-setup-state-space! (constraint-system)
  (:documentation
   "=> Called for effect.

   Adds state-space object to STATE-CONSTRAINT-SYSTEM.
   Object holds the variables of constraint-system.

   + CONSTRAINT-SYSTEM is an essential-state-constraint-system object
     whose state-space has not been instantiated.

   This procedure:
   + Sets STATE-SPACE to an initial state-space object."))

(defmethod cs-setup-state-space! ((constraint-system essential-state-constraint-system))

  "=> Called for effect.

   Adds state-space object to CONSTRAINT-SYSTEM.
   See defgeneric for details."

  (with-slots (state-space state-space-type) constraint-system
    (setf state-space

          ;; State space initially contains no variables.
          (make-instance state-space-type :source constraint-system))

    T))
