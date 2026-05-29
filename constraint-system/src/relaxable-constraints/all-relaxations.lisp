;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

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
;;;     5)      Returning All Explanations and Conflicts
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric all-explanations-and-conflicts-of-constraints
    (constraint-system constraints &key method test)
  (:documentation
   "Let CONSTRAINTS be a set of constraints of CONSTRAINT-SYSTEM, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns all explanations and minimal conflicts of CONSTRAINTS,
   where each explanation is a maximal relaxation / exclusion set pair, and

   A conflict of CONSTRAINTS is an inconsistent subset of CONSTRAINTS.
   A minimal conflict is a conflict, no subset of which is a conflict.

   Method is the method used to extract ALL explanations and conflicts.

       :DAA-Min-Unsat - Method exploits a dual relationship between
          minimal conflicts (unsatisfiable sets of constraints and
          maximal satisfiable sets of constraints to efficiently search
          for all minimal conflicts.  Taken directly from pp 5-8
          (pseudo code on 7) of James Bailey and Peter J. Stuckey, listed above."))

(defmethod all-explanations-and-conflicts-of-constraints
    ((constraint-system relaxable-constraint-system)
     Constraints &key (method :DAA-Min-Unsat) (test #'eql))

  "Let CONSTRAINTS be a set of constraints of CONSTRAINT-SYSTEM, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns all explanations and minimal conflicts of CONSTRAINTS,
   where each explanation is a maximal relaxation / exclusion set pair, and

   A conflict of CONSTRAINTS is an inconsistent subset of CONSTRAINTS.
   A minimal conflict is a conflict, no subset of which is a conflict.

   Method is the method used to extract ALL explanations and conflicts.

       :DAA-Min-Unsat - Method exploits a dual relationship between
          minimal conflicts (unsatisfiable sets of constraints and
          maximal satisfiable sets of constraints to efficiently search
          for all minimal conflicts.  Taken directly from pp 5-8
          (pseudo code on 7) of James Bailey and Peter J. Stuckey, listed above."

  (case method

    (:DAA-Min-Unsat
     (daa-min-unsat constraint-system constraints :test test))

    (otherwise

     (error "Method ~a for all-conflict-of-constraints is not supported.
           for constraint-system ~a and constraints ~a with test ~a."
            method constraint-system constraints test))))
