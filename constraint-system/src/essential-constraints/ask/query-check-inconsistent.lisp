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
;;;  Support for Checking Inconsistency of a State Constraint Systems
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Note: Check-Inconsistent? is an internal function, called by external functions
;;; inconsistent? inconsistent-with? ...

(defgeneric check-inconsistent? (constraint-system
                                 &key
                                   base-constraints-consistent-with-all-assignments?
                                   initialize? perform-search?
                                   return-good? save-learned-clauses?
                                   &allow-other-keys)

  (:documentation "Checks inconsistency of CONSTRAINT-SYSTEM.
                   Returns (values INCONSISTENT? GOOD).

                   Important: CHECK-INCONSISTENT? and its parent, INCONSISTENT?,
                   mediate ALL inconsistency checks between higher-level routines
                   and subclass constraint solver.

                   INCONSISTENT? is the equivalent parent function that
                   speaks the language of an external candidate generator,
                   in terms of changing assignments and goods on assignments.
                   CHECK-INCONSISTENT? is the inward pointing function that
                   interacts with internal inconsistency algorithms in terms
                   of changing constraints and goods on constraints.

                   + INCONSISTENT? is T iff solver determines that
                     CONSTRAINT-SYSTEM has no assignment consistent
                     with system's constraints.

                   If CONSTRAINT-SYSTEM is found CONSISTENT,
                   then a GOOD is returned.

                   + A GOOD is a subset of the constraints sufficient to ensure that
                     CONSTRAINT-SYSTEM is consistent.

                     Note: Here a GOOD is a set of constraint or assignment objects.
                     The caller is responsible for translating these
                     to another form.

                   + If INITIALIZE? is True, then resets all variables
                     before checking inconsistency;
                     otherwise, updates incrementally from previous values.

                   + If PERFORM-SEARCH? is TRUE, and propagation is consistent,
                     then if CONSTRAINT-SYSTEM supports search, then
                     CHECK-INCONSISTENT? continues with a full
                     search-based satisfiability test.

                   + If RETURN-GOOD? is TRUE and consistency is found,
                     then returns a GOOD, when CONSTRAINT-SYSTEM supports
                     GOOD extraction.

                   + If SAVE-LEARNED-CLAUSES? is True, then saves learned conflicts
                     between successive invocations, when this functionality is supported.

                   Side Effect: Inference based solvers often maintain pruned domains,
                   computed by propagation, and a set of support for the
                   derivation of these pruned domains.  Search-based solvers sometimes
                   maintain a set of learned conflicts.  Solvers can maintain a mixture of both."))

;;; To Do:
;;; - Differentiate between systems that return a conflict as a set of constraints,
;;;   from those that return a set of state assignments.
;;;   - Does ISAT and the TMS return conflicts as clauses, or as state assignments?

(defmethod check-inconsistent? ((constraint-system essential-constraint-system)
                                &key
                                  (base-constraints-consistent? T)
                                  (added-constraints '())

                                  (initialize? nil)
                                  (perform-search? T)
                                  (save-learned-clauses? nil)
                                  (return-good? T)
                                  &allow-other-keys)

  "Implements consistency check for state CONSTRAINT-SYSTEM.
   See defgeneric for details.

   This implementation of the method calls the constraint system's
   standard consistency procedure.
   This procedure is not able to extract a good, which specifies
   why theory is consistent."

  (when initialize?
    (debug-print-for :CS t "Initializing ~A." constraint-system)

    (initialize! constraint-system))

  (debug-print-for :CS t "Updated consequences ~A." constraint-system)

  ;; Checking inconsistency.

  ;; Update inconsistency results based on the consequences of any
  ;; changed constraints or assignments.
  (update-inconsistent! constraint-system
                        :base-constraints-consistent? base-constraints-consistent?
                        :added-constraints added-constraints
                        :initialize? initialize?

                        :perform-search? perform-search?
                        :save-learned-clauses? save-learned-clauses?
                        :derive-good? return-good?)

  (let ((inconsistent? (lookup-inconsistent? constraint-system)))

    (cond (inconsistent?

           ;; Determined that constraints are inconsistent.
           (debug-print-for :CS t "  ~A is inconsistent." constraint-system)
           (values T nil))

          (:otherwise

           ;; Determined that constraints are consistent.
           (debug-print-for :CS t "  ~A is consistent." constraint-system)

           (if return-good?
               (let ((good (extract-good constraint-system)))
                 (values nil good))
               (values nil nil))))))
