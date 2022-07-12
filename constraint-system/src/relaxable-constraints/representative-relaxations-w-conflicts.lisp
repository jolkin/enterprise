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
;;;     8)      Representative Explanations and their Conflicts
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Optimization:
;;; o Could improve efficiency by searching the returned conflicts first,
;;;   to explain each exclusion, and then generating the conflicts via
;;;   consistency tests if a suitable conflict doesn't already exist.

(defgeneric Representative-Explanations-with-Explained-Exclusions
    (constraint-system constraints &key base-constraints test)
  (:documentation
   "Let CONSTRAINTS and BASE-CONSTRAINTS be disjoint constraints of CONSTRAINT-SYSTEM,
   whose union is inconsistent, and let TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns (values REPRESENTATIVE_EXPLANATIONS MINIMAL_CONFLICTS)
   where
      minimal_conflicts is a (partial) list of minimal conflicts
         of CONSTRAINTS u BASE_CONSTRAINTS, and

      explanation_i in representative explanations is a
         is a triple (R_i, Exc_i, Exp_Exc_i>

   where R_i subset CONSTRAINTS, is a maximal relaxation of CONSTRAINTS u BASE-CONSTRAINTS,
         Exc_i is the exclusion set of R_i (constraints - R_i), and
         Exp_Exc_i is a list of explanations EE_ij for each exclusion Exc_ij in Exc_i
            where EE_IJ = <exc_ij, explanation_ij> such that
               {exc_ij} u explanation_ij forms a minimal conflict of
               {exc_ij} u R_i u BASE-CONSTRAINTS.

   A set of explanations is representative if it contains a relaxation containing
   constraint C when C appears in some maximal relaxation, and if it contains an
   exclusion set containing constraint C when C appears in some minimal exclusion set. "))

(defmethod Representative-Explanations-with-Explained-Exclusions
    ((constraint-system relaxable-constraint-system)
     Constraints &key (base-constraints '()) (test #'eql))

  "Let CONSTRAINTS and BASE-CONSTRAINTS be disjoint constraints of CONSTRAINT-SYSTEM,
   whose union is inconsistent, and let TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns (values REPRESENTATIVE_EXPLANATIONS MINIMAL_CONFLICTS)
   where
      minimal_conflicts is a (partial) list of minimal conflicts
         of CONSTRAINTS u BASE_CONSTRAINTS, and

      explanation_i in representative explanations is a
         is a triple (R_i, Exc_i, Exp_Exc_i>

   where R_i subset CONSTRAINTS, is a maximal relaxation of CONSTRAINTS u BASE-CONSTRAINTS,
         Exc_i is the exclusion set of R_i (constraints - R_i), and
         Exp_Exc_i is a list of explanations EE_ij for each exclusion Exc_ij in Exc_i
            where EE_IJ = <exc_ij, explanation_ij> such that
               {exc_ij} u explanation_ij forms a minimal conflict of
               {exc_ij} u R_i u BASE-CONSTRAINTS.

   A set of explanations is representative if it contains a relaxation containing
   constraint C when C appears in some maximal relaxation, and if it contains an
   exclusion set containing constraint C when C appears in some minimal exclusion set. "

  (multiple-value-bind (explanations conflicts)
      (representative-explanations-of-constraints constraint-system
                                                  constraints
                                                  :base-constraints base-constraints
                                                  :test test)

    (values
     (loop for (relaxation exclusion) in explanations
        collecting (list relaxation
                         exclusion
                         (preferred-conflicts-of-explanation constraint-system
                                                             relaxation exclusion
                                                             :base-constraints
                                                             base-constraints)))
     conflicts)))
