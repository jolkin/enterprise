;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

;;; Last update: April 7th, 2015.

(in-package :CS)

;;;   ***
;;;   *** Processing the Effects of Adding and Removing Assignments
;;;   *** to Conditional Variables:
;;;   ***

(defmethod added-true! ((assignment cv-assignment) &key &allow-other-keys)

  "=> Called for effect.
  Processes the effects of assignment changing from unassiged to True.
  See documentation associated with generic function."

  (loop for constraint in (cv-assignment-constraints assignment)
     when (and (not (constraint-removed? constraint))
               (guard-satisfied? constraint))

     do (with-slots (constraint-system) constraint

          (debug-print-for :CS t "  ~A activates ~A, inserting into ~a."
                           assignment constraint constraint-system)

          (insert-active-constraint! constraint-system constraint))))


(defmethod added-false! ((assignment cv-assignment) &key &allow-other-keys)

  "=> Called for effect.
  Processes the effects of assignment changing from unassigned to false.
  See documentation associated with generic function."

  (error "Supplied false to assert for ~a. It is not currently supported." assignment))

;;; Fix:
;;; o Whe (de)activating constraints, think through using
;;;   the flag active?, versus re-evaluating guard-satisfied?.
;;;   Which works correctly for conjunctive guards?
;;; o Make sure that the distinction between removed and active is
;;;   maintained in a consistent manner.
(defmethod removed-true! ((assignment cv-assignment) &key &allow-other-keys)

  "=> Called for effect.
  Processes the effects of assignment changing from TRUE to unassigned.
  See documentation associated with generic function."

  ;; Those inserted constraints that are activated by assignment
  ;; just shifted from active to inactive.
  (debug-print-for :CS t "  ~A influences the following constraints: ~A"
                   assignment (cv-assignment-constraints assignment))

  (loop for constraint in (cv-assignment-constraints assignment)

     do (cond ((and (not (constraint-removed? constraint))
                    (active? constraint))

               ;; Deactive inserted constraint.
               (with-slots (constraint-system) constraint

                 (debug-print-for :CS t "  Unasserting ~A deactivates ~A, removing it from ~a."
                                  assignment constraint constraint-system)

                 (remove-active-constraint!  constraint-system constraint)))

              ((not (active? constraint))
               (debug-print-for :CS t "  ~A is already inactive."
                                constraint))

              (:otherwise
               (debug-print-for :CS t "  ~A is already removed."
                                constraint)))))

(defmethod removed-false! ((assignment cv-assignment) &key &allow-other-keys)

  "=> Called for effect.
  Processes the effects of assignment changing from False to unassigned.
  See documentation associated with generic function."

  (error "Supplied false to unassert for ~a. It is not currently supported." assignment))
