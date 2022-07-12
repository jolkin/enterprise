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

;;;   ***
;;;   *** Translating Conditional Constraint and Variable Guards to OpSAT's External Form
;;;   ***

;;; Used by Extract-Conflict

(defgeneric cc-guard-to-truth-assignments (CC)
  (:documentation
   "=> sexpression.
   Returns expression denoting the truth assignment to the
   guard propositions of CC.
   + CC is a conditional constraint object.
   + If CC's guard always holds (is +true+),
     then returns +true+.

     If CC'c guard is a list of propositions P (e.g., (= variable value)),
     then returns (= P truth-assignment)
     where truth-assignment is one of +true+, +false+, or +none+,
     depending on whether P is assigned +true+, +false+
     or unspecified in the current state of the constraint system of CC."))

;;; Fix:
;;; o Can guard be an empty list?
;;;   If so, this returns the empty list, but previous implementations returned +true+:
;;     (if (null guard)
;;         +true+
;;         (mapcar #'cs-proposition-to-truth-assignment ;; formerly constraint-system-assignment-description-w-truth
;;                 guard))))
;;;   Which should this return?

(defmethod cc-guard-to-truth-assignments ((cc conditional-constraint))

  "=> sexpression.
   Returns expression denoting the truth assignment to the
   guard propositions of CC.  See defgeneric for details."

  (with-slots (guard) cc

    (if (eql guard +true+)

        guard

        (loop for proposition in guard
           collecting
             (cs-proposition-to-truth-assignment proposition)))))
