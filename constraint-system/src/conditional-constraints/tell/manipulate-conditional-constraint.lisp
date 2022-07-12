;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2015 Brian C. Williams, MIT.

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
;;;                Interacting with Conditional Constraints
;;;
;;; ***********************************************************************

;;; Note [insert|remove]-active-constraint functions for inserting and
;;; removing conditional constraints that are already associated with
;;; a conditional constraint system.

;;;   ***
;;;   *** Inserting Conditional Constraints
;;;   ***

(defmethod insert-constraint ((constraint-system conditional-constraint-system)
                              (constraint conditional-constraint))

  "=> T or nil.
   Inserts CONSTRAINT into its CONSTRAINT-SYSTEM.
   See documentation associated with generic function."

  ;; Note: The :around method for essential-constraint-system ensure that
  ;;       constraint is flagged as not removed.

  ;; A conditional constraint is only inserted if it's guard is satisfied.
  ;; If this is the case, then insert the constraint.
  (cond ((guard-satisfied? constraint)
         (debug-print-for :CS t "  guard satisfied, inserting constraint.")
         (insert-active-constraint! constraint-system constraint)
         (values T))

        (:otherwise
         (debug-print-for :CS t
                          "  guard unsatisfied, not inserting constraint.")
         (values nil))))


;;;   ***
;;;   ***  Removing Conditional Constraints
;;;   ***

(defmethod remove-constraint ((constraint-system conditional-constraint-system)
                              (constraint conditional-constraint))

  "=> T or nil.
   Removes CONSTRAINT from CONSTRAINT-SYSTEM.
   See documentaiton associated with generic function."

  ;; The remove-constraint :around method from essential-constraint
  ;; ensures that this method is ONLY called if constraint was inserted
  ;; and is being removed (as opposed to being removed when already removed.).
  ;; Nothing needs to be done if the constraint is already removed.

  ;; A conditional constraint is only inserted if it's guard is satisfied.
  ;; If this is the case, then remove the constraint.
  (cond ((guard-satisfied? constraint)
         (debug-print-for :CS t "  ~A guard satisfied (active), removing constraint."
                          constraint)
         (remove-active-constraint! constraint-system constraint)
         (values T))

        (:otherwise
         (debug-print-for :CS t
                          "  ~A guard unsatisfied, constraint was already removed."
                          constraint)
         (values nil))))
