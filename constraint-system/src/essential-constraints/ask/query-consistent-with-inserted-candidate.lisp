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

;;; OpSat Enumerator's interface to its Constraint-System:
;;; Query Constraints Consistent with Current Search State.


;;; Module Interface:
;;; o consistent-with-inserted-candidate?

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Support Functions
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Fix:
;;; o Make this a function on (constraint-system essential-constraint-system),
;;;   rather than search-problem.
;;;   o Move to constraint-system.
;;;   o Update doc strings.
;;;   o Export function.
;;;   o Document within constraint-system.

(defgeneric consistent-with-inserted-candidate?
    (constraint-system
     &key source perform-search? return-conflict? &allow-other-keys)
  (:documentation
   "=> (VALUES FEASIBLE? CONFLICT).
   Given a CONSTRAINT SYSTEM that has asserted
   the assignments of the current candiadate search state,
   Check this current state assignment against the
   BASE, SAT and UNSAT constraints of CONSTRAINT-SYSTEM.

   + SOURCE is an sexpression, indicating the caller of the consistency check.

   + If PERFORM-SEARCH? is T, then checks consistency using tree search,
     Else performs an incomplete consistency checking using local propagation.

   + If RETURN-CONFLICT? IS T, then returns conflicts or goods when tests fail.

   Returns values: FEASIBLE? and CONFLICT.

   + FEASIBLE? is True iff base+sat constraints are satisfied
     and if base+unsat constraints are violated.
     state.  If FEASIBLE? is false, then CONFLICT is a subset of
     the current assignment that makes constraint system
     infeasible (violates base+sat or entails base+unsat).

   + If RETURN-CONFLICT? is T
     Then CONFLICT is a list of TRUTH-ASSIGNMENTS or
     :CURRENT, representing the current state assignment.
     Each truth assignment includes as its proposition,
     a constraint-system state-assignment object.
     Else CONFLICT is nil."))

(defmethod consistent-with-inserted-candidate?
    ((constraint-system essential-constraint-system)
     &key (source :unknown)
       (perform-search? T)
       (return-conflict? T)
       (hybrid-conflict? nil)
       &allow-other-keys)

  "=> (VALUES FEASIBLE? CONFLICT).
   Given a CONSTRAINT SYSTEM that has asserted
   the assignments of the current candiadate search state,
   Check this current state assignment against the
   BASE, SAT and UNSAT constraints of CONSTRAINT-SYSTEM.
   See defgeneric."

  ;; Check consistency of the constraint system.
  ;;  (when *bfs-debug*
  ;;    (format t "~%  Test current state for consistency:"))

  (let ((satisfied? nil)
        (conflict nil))

    ;; First check the SAT constraints...
    (multiple-value-setq (satisfied? conflict)
      (achieves-problem-SAT-constraints-list?
       constraint-system source perform-search? return-conflict? hybrid-conflict?))

    ;; ... then check the UNSAT constraints.
    (when satisfied?
      (multiple-value-setq (satisfied? conflict)
        (achieves-problem-UNSAT-constraints-list?
         constraint-system source perform-search? return-conflict?))) ;; return-good? = return-conflict?

    (values satisfied? conflict)))


(defgeneric achieves-problem-SAT-constraints-list?
    (constraint-system source perform-search? return-conflict? hybrid-conflict?)
  (:documentation
   "=>  (values CONSISTENT? CONFLICT)
    Checks if the current search-state, inserted into CONSTRAINT-SYSTEM,
    is consistent with the problem's BASE + SAT constraints, for each set of
    SAT constraints.

    + If SAT constraints list is :NO-SAT-CONSTRAINTS or the empty list,
      then test immediately succeeds.

    + If Sat constraints list contains as an element the empty list '(),
      then BASE is tested for consistency.

    + SOURCE is an sexpression, indicating the caller of the consistency check.

    + If PERFORM-SEARCH? is true, tests consistency using full search,
      otherwise, performs constraint propagation only.
      ASSUMES the current search-state has already been inserted into
      CONSTRAINT-SYSTEM.

   + If RETURN-CONFLICT? IS T, then returns conflicts when tests fail.

    RETURNS (values CONSISTENT? CONFLICT).
    + CONFLICT is a list of TRUTH-ASSIGNMENTS or
      :CURRENT, representing the current state assignment.
      Each truth assignment includes as its proposition,
      a constraint-system state-assignment object."))

;;; Fix:
;;; o In the call to CONSISTENT-WITH?
;;;   - :source was dropped when consistent-with was changed.
;;;     I've added it back in.  Check that consistent-with can handle :source.

;;; Check:
;;; o When conflict is nil, it is interpreted as the current
;;;   state being the conflict.  However, couldn't nil denote the
;;;   conflict of empty, assignments, in which case everything is
;;;   inconsistent?  Check and correct this.

(defmethod achieves-problem-SAT-constraints-list?
    ((constraint-system essential-constraint-system) source perform-search? return-conflict? hybrid-conflict?)

  "=> (values CONSISTENT? CONFLICT)
   Checks if the current search-state, inserted into CONSTRAINT-SYSTEM,
   is consistent with the problem's BASE + SAT constraints, for each set of
   SAT constraints.
   See defgeneric for details."

  (let ((sat-constraints-list
         (constraint-system-sat-constraints-list constraint-system)))

    (cond ((or (eql sat-constraints-list :no-sat-constraints)
               (null sat-constraints-list))

           ;; No SAT constraints to test, return success.
           ;;    (when *bfs-debug*
           ;;      (format t "~%  No Sat constraints to satisfy." ))
           (values T nil))

          (:else

           ;; There are one or more sets of SAT constraints,
           ;; check each set against base constraints do determine
           ;; consistency.

           ;;      (when *bfs-debug*
           ;;      (format t "~%  Check if satisfies SAT constraints? ~a"
           ;;        sat-constraints))

           (loop with consistent?
              with constraint-system-conflict

              for sat-constraints in sat-constraints-list
              do
              ;; Check consistency of next set.

              ;; To Do:
              ;; o Definitely a bad idea to tie this to isat this way,
              ;;   but I think they're already checking all that

              ;; (format t " Checking consistency ~A~%" constraint-system

                (multiple-value-setq (consistent? constraint-system-conflict)
                  (consistent-with? constraint-system
                                    :added-constraints sat-constraints
                                    :source source
                                    :perform-search? perform-search?
                                    :save-learned-clauses? T
                                    ;; :save-learned-clauses? t
                                    ;;    This is dangerous because
                                    ;;    there can be multiple, contradictory
                                    ;;    sets of SAT constraints. Removed until
                                    ;;    dynamic CSPs are implemented correctly.
                                    :return-conflict? return-conflict?
                                    :hybrid-conflict? hybrid-conflict?))

              ;; (when *bfs-debug*
              ;;   (format t "~%  Consistent = ~a for SAT constraint ~% ~a"
              ;;      consistent? sat-constraints))

              unless consistent?
              ;; Set is inconsistent, return failure
              do (cond ((null constraint-system-conflict)
                        (return (values nil :CURRENT)))
                       (:else
                        ;; (when *bfs-debug*
                        ;;  (format t "~%  ~%  Resulting conflict: ~a"
                        ;;    constraint-system-conflict))
                        (return (values nil constraint-system-conflict))))

              finally
              ;; All sets are consistent, return success.

                (return (values T nil)))))))

;;; Check:
;;; o When conflict is nil, it is interpreted as the current
;;;   state being the conflict.  However, couldn't nil denote the
;;;   conflict of empty assignments, in which case everything is
;;;   inconsistent?  Check and correct this.

;;; To Do:
;;; o Implement base-constraints-consistent-with-all-assignments? properly.

(defgeneric achieves-problem-unsat-constraints-list?
    (constraint-system source perform-search? return-good?)
  (:documentation
   "=> (values INCONSISTENT? CONFLICT)
   Checks if the current search-state, inserted into CONSTRAINT-SYSTEM,
   is inconsistent with the problem's BASE + UnSat constraints, for each set of
   UnSat constraints.
   + If UnSat constraints list is :NO-UNSAT-CONSTRAINTS or an empty list,
     then test immediately succeeds.
   + If UnSat constraint list is an empty list '(), then BASE
     is tested for inconsistency.

   + SOURCE is an sexpression, indicating the caller of the consistency check.

   + If PERFORM-SEARCH? is T, then checks consistency using tree search,
     Else performs an incomplete consistency checking using local propagation.

   + If RETURN-GOOD? IS T, then returns good when tests fail.

   + ASSUMES the current search-state has already been inserted into
     CONSTRAINT SYSTEM.

   + Note: For most applications the base constraints should be
     consistent for all extensions to current state.

   + RETURNS (values INCONSISTENT? CONFLICT).
   + CONFLICT is a subset of the current state sufficient
     to ensure that a set of unsat constraints is satisfied.
     In particular, a conflict is a list of TRUTH-ASSIGNMENTS or
     :CURRENT, representing the current state assignment.
     Each truth assignment includes as its proposition,
     a constraint-system state-assignment object."))

(defmethod achieves-problem-unsat-constraints-list?
    ((constraint-system essential-constraint-system) source perform-search? return-good?)

  "=> (values INCONSISTENT? CONFLICT)
   Checks if the current search-state, inserted into CONSTRAINT-SYSTEM,
   is inconsistent with the problem's BASE + UnSat constraints, for each set of
   UnSat constraints.
   See defgeneric for details."

  (let ((unsat-constraints-list
         (constraint-system-unsat-constraints-list constraint-system)))
    (cond ((or (eql unsat-constraints-list :no-unsat-constraints)
               (null unsat-constraints-list))

           ;; No SAT constraints to test, return success.

           ;; (when *bfs-debug*
           ;;    (format t "~%  No unsat constraints to satisfy." ))
           (values T nil))

          (:else

           ;; There are one or more sets of UNSAT constraints,
           ;; check each set against base constraints do determine
           ;; inconsistency.

           ;; (when *bfs-debug*
           ;;        (format t "~%  Check if satisfies sets of UNSAT constraints ~a"
           ;;          unsat-constraints-list))

           (loop with inconsistent?
              with constraint-system-conflict
              for unsat-constraints in unsat-constraints-list
              do

              ;; Check inconsistency of next set.
                (multiple-value-setq
                    (inconsistent? constraint-system-conflict)
                  (inconsistent-with?
                   constraint-system
                   :added-constraints unsat-constraints
                   :source source
                   :base-constraints-consistent? T
                   :perform-search? perform-search?
                   :save-learned-clauses? nil
                   :return-good? return-good?))

              ;; (when *bfs-debug*
              ;;   (format t "~%  Inconsistent? = ~a for unsat constraints ~% ~a"
              ;;      inconsistent? unsat-constraints))
              unless inconsistent?
              do

              ;; Set is NOT inconsistent, return failure.
                (cond ((null constraint-system-conflict)
                       (return (values nil :CURRENT)))
                      (:else
                       ;; (when *bfs-debug*
                       ;; (format t "~%  ~%  Resulting conflict: ~a"
                       ;;    constraint-system-conflict))
                       (return (values nil constraint-system-conflict))))
              finally
              ;; All sets are inconsistent, return success.
                (return (values T nil)))))))
