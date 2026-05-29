;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;; ***********************************************************************
;;;
;;;                Support Methods for Checking Consistency
;;;         Required by any Subclass of Conditional-Constraint-System
;;;
;;; ***********************************************************************

;;; Important:  All subclasses of conditional-constraint-system and
;;;             their elements, MUST implement the following methods:

;;;   ***
;;;   ***  Inserting Active Constraints
;;;   ***

(defgeneric insert-active-constraint! (constraint-system constraint)

  (:documentation
   "=> Called for effect.
    Inserts CONSTRAINT into its CONSTRAINT-SYSTEM,
    given that CONSTRAINT is active, and constraint is currently removed.
    Unconditional constraints are always active, conditional constraints are
    active if their variables are active and their guards are satisfied.

    Function queues up incremental propagation, used to answer queries.
    Propagation is not initiated by this function, but when a query is made.
    + CONSTRAINT-SYSTEM is a constraint system object.
    + CONSTRAINT is a constraint object of CONSTRAINT-SYSTEM.

    CONSTRAINT itself must have been created earlier using NEW-CONSTRAINT."))

(defmethod insert-active-constraint!
    ((constraint-system conditional-constraint-system)
     (constraint conditional-constraint))
  "=> Called for effect.
   Inserts CONSTRAINT into CONSTRAINT-SYSTEM, given that
   CONSTRAINT's guard is satisfied, and constraint is currently removed.
   Assumes that constraint is a CONDITIONAL-CONSTRAINT object.

   See comments associated with insert-constraint!"

  (error "Implement insert-active-constraint? for ~a,
           a subclass of conditional-constraint system."
         constraint-system))

;;;   ***
;;;   ***  Removing Active Constraints
;;;   ***

(defgeneric remove-active-constraint! (constraint-system constraint)

  (:documentation
   "=> Called for effect.
    Removes CONSTRAINT from CONSTRAINT-SYSTEM, given that
    CONSTRAINT is up to now active, and constraint is
    currently inserted.
    + CONSTRAINT-SYSTEM is a constraint system object.
    + CONSTRAINT is a constraint object of CONSTRAINT-SYSTEM.

    Unconditional constraints are always active, conditional constraints are
    active if their variables are active and their guards are satisfied.

    Function updates queues for incremental propagation, used to answer queries.
    Propagation is not initiated by this function, but when a query is made."))

(defmethod remove-active-constraint! ((constraint-system conditional-constraint-system)
                                      (constraint conditional-constraint))
  "=> Called for effect.
   Removes CONSTRAINT from CONSTRAINT-SYSTEM, given that
   CONSTRAINT's guard is satisfied, and constraint is currently inserted.
   Assumes that constraint is a CONDITIONAL-CONSTRAINT object.

   See comments associated with insert-constraint!"

  (error "Implement remove-active-constraint!"))
