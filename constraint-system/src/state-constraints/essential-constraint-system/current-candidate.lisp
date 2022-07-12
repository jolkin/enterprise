;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2016 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;; This file contains procedures for setting and querying the current
;;; search state.

;;; Interface Functions:
;;; o new-candidate-state
;;; o initialize-candidate-state!
;;; o set-current-candidate!
;;; o current-cs-candidate

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Objects
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defstruct variable-state
  variable
  (previous-assignment :unassigned)
  (current-assignment :unassigned))

;;; FIX:
;;; o Change slot:
;;;   (candidate-state search-problem) -> (candidate-state constraint-system)

(defun new-variable-state-for-variable! (cs-variable constraint-system)
  "=> Called for effect.
  Associates with CS-VARIABLE, a variable-state object,
  which tracks changes to cs-variable as the current candidate changes.
  + CONSTRAINT-SYSTEM is an essential-state-constraint-system object.
  + cs-variable is a constraint-system variable object, corresponding to
    a decision variable of CONSTRAINT-SYSTEM."
  (setf (gethash cs-variable (candidate-state constraint-system))
        (make-variable-state :variable cs-variable)))

(defun get-variable-state-for-assignment (cs-assignment constraint-system)
  "=> variable-state
   Returns the variable-state of CONSTRAINT-SYSTEM that corresponds to the
   variable of CS-ASSIGNMENT.
   + CONSTRAINT-SYSTEM is an essential-state-constraint-system object.
   + CS-ASSIGNMENT is a variable/value assignment of CONSTRAINT-SYSTEM. "
  (gethash (cs-assignment-variable cs-assignment)
           (candidate-state constraint-system)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Interface functions
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun new-candidate-state ()
  "Creates a new candidate-state object,
   used to record the current and preceding candidate assignment.
   The current and previous candidate is used by constraint system
   to decide how to incrementally change assertions, as candidates change.

   CANDIDATE-STATE is encoded as a hashtable that maps cs-variables to variables states,
   denoting the previous and current assignment to that variable."
  (make-hash-table))

(defgeneric initialize-current-candidate! (constraint-system cs-decision-variables)
  (:documentation
   "=> Called for effect.
   Initialize current candidate for CONSTRAINT-SYSTEM to be
   assignments to CS-DECISION-VARIABLES,and to no candidate inserted.
   + CONSTRAINT-SYSTEM is a constraint system object.
   + CS-DECISION-VARIABLES is a subset of the cs-variables of CONSTRAINT-SYSTEM
     that are decision variables assigned by a candidate."))

(defmethod initialize-current-candidate!
    ((constraint-system  essential-state-constraint-system)  cs-decision-variables)
  "=> Called for effect.
   Initialize current candidate for CONSTRAINT-SYSTEM to be
   assignments to CS-DECISION-VARIABLES,and to no candidate inserted."

  ;; Create a new object for tracking changes in the current candidate,
  ;; defined over cs decision variables.
  (initialize-candidate-state! constraint-system
                               cs-decision-variables)

  ;; Clear the constraint system of the current search state.
  (clear-current-candidate-from-constraints! constraint-system))

(defun initialize-candidate-state! (constraint-system cs-variables)
  "Creates candidate-state for CONSTRAINT-SYSTEM,
   used to record the current and previous candidate state returned.
   + CONSTRAINT-SYSTEM is an essential-state-constraint-system object.
   + CS-VARIABLES is a list of CONSTRAINT-SYSTEM variable objects,
     denoting the decision-variables that define a candidate."

  (setf (candidate-state constraint-system) (new-candidate-state))

  (dolist (cs-variable cs-variables)
    (new-variable-state-for-variable! cs-variable constraint-system)))

(defgeneric set-current-candidate!
    (constraint-system cs-candidate)
  (:documentation
   "=> Called for effect.
    Sets CONSTRAINT-SYSTEM's current candidate to be cs-candidate.
    Function called for effect, not value.
   + CONSTRAINT-SYSTEM is an essential-state-constraint-system object.
    + CS-CANDIDATE is a list of constraint-system variable assignments,
      which is an assignment to the decision variables of constraint-system."))

(defmethod set-current-candidate!
    ((constraint-system essential-state-constraint-system) cs-candidate)

  "=> Called for effect.
    Sets CONSTRAINT-SYSTEM's current candidate to be CS-CANDIDATE,
    a list of constraint-system assignments.
    Function called for effect, not value.
    See defgeneric."

  ;;  (declare (ignore full-assignment-supplied?))

  ;; Note: In the following, all assignments are cangen (SSM) assignment objects.

  ;; Record the current state as the previous state.
  ;; Sets up the new current state,

  ;; The candidate-state captures the current and previous candidate
  ;; assignment to each variable.  It maps each variable to a variable state.
  ;; The variable-state then specifies the previous state and current
  ;; state value for that variable.

  ;; Shift record of current-state to previous-state.
  (flet ((update-previous-assignment (variable state)
           (declare (ignore variable))
           (setf (variable-state-previous-assignment state)
                 (variable-state-current-assignment state)))
         (reset-current-assignment (variable state)
           (declare (ignore variable))
           (setf (variable-state-current-assignment state) :unassigned)))

    (declare (dynamic-extent #'update-previous-assignment))
    (declare (dynamic-extent #'reset-current-assignment))

    (maphash #'update-previous-assignment (candidate-state constraint-system))
    (maphash #'reset-current-assignment (candidate-state constraint-system)))

  ;; Record the assignments of candidate as the current assignment.
  (dolist (new-assignment cs-candidate)
    (setf (variable-state-current-assignment
           ;; Gets the variable-state object corresponding to the variable of new assignment.
           (get-variable-state-for-assignment new-assignment constraint-system))
          new-assignment))
  T)

(defgeneric current-cs-candidate
    (constraint-system)
  (:documentation
   "=> (LIST CS-ASSIGNMENT)
    Returns the current candidate,
    specified as a list of constraint-system assignment objects,
    one for each decision variable.
   + CONSTRAINT-SYSTEM is an essential-state-constraint-system object."))

(defmethod current-cs-candidate
    ((constraint-system essential-state-constraint-system))

  "=> (LIST DECISION-ASSIGNMENT-OBJECTS)
   Returns the current candidate,
   specified as a list of constraint-system assignment objects,
   one for each decision variable.
   See defgeneric."
  (let ((out nil))
    (flet ((collect-assignment (var state)
             (declare (ignore var))
             (when (not (equal (variable-state-current-assignment state) :unassigned))
               (push (variable-state-current-assignment state) out))))
      (declare (dynamic-extent #'collect-assignment))

      (maphash #'collect-assignment (candidate-state constraint-system)))

    (values (nreverse out))))
