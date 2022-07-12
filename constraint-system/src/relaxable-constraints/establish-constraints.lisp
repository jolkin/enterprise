;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Interface Function: Establish-Constraints!
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric establish-constraints! (constraint-system constraints-to-establish)
  (:documentation "=> called for effect.
                   Let CONSTRAINTS-TO-ESTABLISH be a subset of
                   the constraints of CONSTRAINT-SYSTEM.
                   Ensures that CONSTRAINTS-TO-ESTABLISH and
                   only those constraints are inserted into CONSTRAINT-SYSTEM.
                   + CONSTRAINT-SYSTEM is an essential constraint system object.
                   + CONSTRAINTS-TO-ESTABLISH is a list of essential constraint
                     objects of CONSTRAINT-SYSTEM.

                   Returns nothing meaningful." ))

(defmethod establish-constraints!
    ((constraint-system relaxable-constraint-system)
     constraints-to-establish)

  "Let CONSTRAINTS-TO-ESTABLISH be a subset of the constraints of CONSTRAINT-SYSTEM.
   Ensures that CONSTRAINTS-TO-ESTABLISH and only those constraints are
   inserted into constraint-system.

   Returns nothing meaningful."

  ;; Mark the constraints that should be inserted.
  (loop for constraint in constraints-to-establish
     do (with-slots (to-be-inserted?) constraint
          (setq to-be-inserted? T)))

  ;; Remove any constraint that is currently inserted but shouldn't.
  (with-slots (inserted-constraints) constraint-system
    (loop for constraint in inserted-constraints
       do (with-slots (to-be-inserted?) constraint
            (unless to-be-inserted?
              (remove-constraint constraint-system constraint)))))

  ;; Add any constraint that should be inserted but currently isn't,
  ;; and clean up the marks.
  (loop for constraint in constraints-to-establish
     do (with-slots (removed? to-be-inserted?) constraint
          (when removed?
            (insert-constraint constraint-system constraint))
          (setq to-be-inserted? nil)))

  T)
