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

;;; Query Constraints Consistent with Candidate.

;;; External Interface:
;;; o check-candidate-against-constraints

;;; FIX:
;;; o Make sure that the unsat base theory works.  It would be better to make it
;;;   so that the set of constraints that need to be entailed
;;;   are explicitly passed.  (particularly since constraints that
;;;   encode the state variable definition need not be entailed).

;;; Optimization:
;;; o If only one set of constraints exists (sat or unsat),
;;;   then we should maintain them as inserted between successive
;;;   states, rather then reinsert them for each call.

;;; To Do:
;;; o Clean up debug-print messages.
;;;   - Add flags for turning on and off tracing in different
;;;     packages, along with trace levels.
;;;   - Too many messages currently.  Commented out for now.
;;; o Extend current candidate so that assignments have a TRUTH-VALUE.

(defgeneric check-candidate-against-constraints
    (search-problem-or-constraint-system cg-or-cs-candidate &key perform-search? &allow-other-keys)
  (:documentation
   "=> (VALUES FEASIBLE? CONFLICT).
   Given a CONSTRAINT-SYSTEM with CS-CANDIDATE
   + 1) update the current candidate to be cg-or-cs-candidate.
   + 2) update the inserted assignments of CONSTRAINT-SYSTEM
     to be the assignments of current candidate, and
   + 1) Check this current candidate against the
     BASE, SAT and UNSAT constraints.

   + SEARCH-PROBLEM is an OPSAT-PROBLEM object.
   + CONSTRAINT-SYSTEM is an essential-state-constraint-system object
     of a SEARCH-PROBLEM..
   + CG-or-CS-CANDIDATE is a candidate assignment for a search-problem
     CANDIDATE GENERATOR or CONSTRAINT-SYSTEM.
   + If PERFORM-SEARCH? is T, then checks consistency using tree search,
     Else performs an incomplete consistency checking using local propagation.

   Returns values: FEASIBLE? and CONFLICT.
   + FEASIBLE? is True iff base+sat constraints are satisfied
     and if base+unsat constraints are violated.
     If FEASIBLE? is false, then CONFLICT is a subset of
     the current candidate that makes constraint system
     infeasible (violates base+sat or entails base+unsat).
   + CONFLICT is a list of STATE-ASSIGNMENTS or
     :CURRENT, representing the current candidate.
     Each assignment in conflict is a cangen state-assignment object."))



(defmethod check-candidate-against-constraints
    ((constraint-system essential-state-constraint-system) cs-candidate
     &key
       (perform-search? T)
       (hybrid-conflict? nil)
       (allow-relaxation? nil)
       (constraint-relaxations '())
       &allow-other-keys)

  "=> (VALUES FEASIBLE? CONFLICT).
   Given a CONSTRAINT-SYSTEM with CS-CANDIDATE
   + 1) update the current candidate to be cs-candidate.
   + 2) update the inserted assignments of CONSTRAINT-SYSTEM
     to be the assignments of current candidate, and
   + 1) Check this current candidate against the
     BASE, SAT and UNSAT constraints.
   See defgeneric for details."

  ;; (format t "Checking current candidate against constraints ~A~%" cs-candidate)

  ;; Update current candidate with the new candidate.
  (set-current-candidate! constraint-system cs-candidate)

  ;; Update constraint system with assignments changed from previous
  ;; to current candidate.
  (switch-previous-to-current-candidate-in-constraints constraint-system)

  (when allow-relaxation?
    ;; Compute constraint relaxations from the candidate.
    (setf constraint-relaxations (compute-relaxations-for-candidate constraint-system cs-candidate)))

  (multiple-value-bind (feasible? cs-conflict)
      (consistent-with-inserted-candidate? constraint-system
                                           :perform-search? perform-search?
                                           :source :CURRENT-CANDIDATE
                                           :return-conflict? T
                                           :hybrid-conflict? hybrid-conflict?)

    ;; Undo the impact of constraint relaxations to the system
    (undo-constraint-relaxations constraint-system constraint-relaxations)

    (values feasible? cs-conflict)))
