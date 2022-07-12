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
;;;     7)      Conflicts of Explanation
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric Preferred-Conflicts-of-Explanation
    (constraint-system ordered-maximal-relaxation exclusion-set &key base-constraints)
  (:documentation
   "Let ORDERED-MAXIMAL-RELAXATION, EXCLUSION-SET and BASE-CONSTRAINTS be disjoint
   sets of constraints,
   ORDERED-MAXIMAL-RELAXATION, is in order of decreasing preference, and
   BASE-CONSTRAINTS + ORDERED-MAXIMAL-RELAXATION is a maximal relaxation with
   complement EXCLUSION-SET.

   Returns an explanation for each excluded value e_i in EXCLUSION-SET,
      comprised of pairs <e_i, explanation_i> such that
      <e_i> o explanation_i o BASE-CONSTRAINTS
      forms the most preferred minimal conflict that is a subset of
      <e_i> o ORDERED-MAXIMAL-RELAXATION o BASE-CONSTRAINTS."))

(defmethod Preferred-Conflicts-of-Explanation
    ((constraint-system relaxable-constraint-system)
     ordered-maximal-relaxation exclusion-set &key (base-constraints '()))

  "Let ORDERED-MAXIMAL-RELAXATION, EXCLUSION-SET and BASE-CONSTRAINTS be disjoint
   sets of constraints,
   ORDERED-MAXIMAL-RELAXATION, is in order of decreasing preference, and
   BASE-CONSTRAINTS + ORDERED-MAXIMAL-RELAXATION is a maximal relaxation with
   complement EXCLUSION-SET.

   Returns an explanation for each excluded value e_i in EXCLUSION-SET,
      comprised of pairs <e_i, explanation_i> such that
      <e_i> o explanation_i o BASE-CONSTRAINTS
      forms the most preferred minimal conflict that is a subset of
      <e_i> o ORDERED-MAXIMAL-RELAXATION o BASE-CONSTRAINTS."

  (loop for e in exclusion-set
     for e-base = (cons e base-constraints)
     for e-explanation = (preferred-conflict-of-constraints
                          constraint-system ordered-maximal-relaxation
                          :method :LexQuicXplain :Base-constraints e-base)
     collecting (list e e-explanation)))
