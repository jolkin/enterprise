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
;;;          Interface Function: Consistent-Constraints?
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric consistent-constraints? (constraint-system constraints-to-test)
  (:documentation
   "=> (values T or nil, (list constraints))
    Checks consistency of constraints, and
    returns a subset of constraints as a conflict.
   + CONSTRAINT-SYSTEM is an essential-constraint-system object.
   + CONSTRAINTS-TO-TEST is a subset of the constraints of CONSTRAINT-SYSTEM.
   Returns (CONSISTENT? CONFLICT).
   + CONSISTENT? is NIL IFF  CONSTRAINTS can be shown as unsatisfiable.
   + CONFLICT is an inconsistent subset of CONSTRAINTS-TO-TEST, if consistent is NIL."))

;;; FIX:
;;; o By default, asks the constraint solver to initialize for every consistency test.
;;;   This is because *default-to-incremental-consistency?* is set to nil.
;;;   This is less efficient, but ITC produces a bug when asked to update
;;;   incrementally. - Peng (?).
;;;   - ITC needs to be fixed.
;;;   - consistent-constraints? should take as input an :initialize? keyword.
(defmethod consistent-constraints?
    ((constraint-system relaxable-constraint-system) constraints-to-test)

  "=> (values consistent? conflict)
   Checks consistency of constraints, and returns an inconsistent subset of
   constraints as a conflict.  See generic method. "

  (establish-constraints! constraint-system constraints-to-test)

  (consistent? constraint-system
               :initialize? (not *default-to-incremental-consistency?*)
               :key #'IDENTITY
               :test #'EQL
               :key-returns-conjunction? nil))

(defgeneric consistent-constraints-without? (constraint-system constraint-to-remove constraints-to-test)
  (:documentation "=> (values T or nil, (list constraints))
                   Checks consistency of CONSTRAINTS with CONSTRAINT removed, and
                   returns an inconsistent subset of those constraints as a conflict.
                   + CONSTRAINT-SYSTEM is an essential-constraint-system object.
                   + CONSTRAINT-TO-REMOVE is a constraint object, and
                   + CONSTRAINTS-TO-TEST is a list, denoting a set of constraint objects.
                   Returns (consistent? conflict).
                   CONSISTENT? is NIL only if CONSTRAINTS-TO-TEST - {CONSTRAINT-TO-REMOVE} can be shown as unsatisfiable.
                   CONFLICT is an inconsistent subset of CONSTRAINTS-TO-TEST - {CONSTRAINT-TO-REMOVE}."))

;;; Optimization:
;;; o Do this without consing.
(defmethod consistent-constraints-without?
    ((constraint-system relaxable-constraint-system)
     (constraint essential-constraint) constraints)

  "=> (Values T or nil, (list constraints))
   Checks consistency of CONSTRAINTS with CONSTRAINT removed, and
   returns an inconsistent subset of those constraints as a conflict."

  ;; Important: Used the function REMOVE rather than delete to avoid
  ;;    side-effecting CONSTRAINTS.
  (let ((test-constraints (remove constraint constraints)))
    (consistent-constraints? constraint-system test-constraints)))
