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
;;;          Interface Function: Consistent-With?
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric consistent-with?
    (constraint-system
     &optional &key added-constraints added-assignments source
                 perform-search? save-learned-clauses?
                 return-conflict? &allow-other-keys)

  (:documentation
   "=>  (values CONSISTENT? CONFLICT)
   Tests the consistency of the current constraints and assignments in
   CONSTRAINT-SYSTEM, conjoined with ADDED-CONSTRAINTS and ADDED-ASSIGNMENTS.

   Note that CONSISTENT-WITH? and INCONSISTENT-WITH? are advanced,
   `full-featured' consistency checking routines, which add
   features, but at the cost of complexity.

   CONSISTENT? is a basic consistency checking routine, sufficient for most
   needs.  It is also the base function for CONSISTENT-WITH?.

   + CONSTRAINT-SYSTEM is an essential-constraint-system object.

   + Each constraint in ADDED-CONSTRAINTS is an essential-constraint object.

   + Each assignment in ADDED-ASSIGNMENTS is a list:
       (VARIABLE-NAME VALUE &optional (TRUTH-VALUE +true+))
     and specifies that assignment proposition (= variable value) has TRUTH-VALUE.

   + SOURCE is an sexpression that indicates the requestor
     of the consistency test.

   + If PERFORM-SEARCH? is TRUE, and propagation is consistent,
     then if CONSTRAINT-SYSTEM supports search, continues with a full
     search-based satisfiability test.

   + If SAVE-LEARNED-CLAUSES? is True, then saves learned conflicts
     between successive invocations, when this functionality is supported.

   + If RETURN-CONFLICT? is TRUE and an inconsistency is found,
     then returns a conflict when CONSTRAINT-SYSTEM supports
     conflict extraction.

   + CONSISTENT? is true unless CONSTRAINT-SYSTEM is proven inconsistent.

   + CONFLICT denotes a subset of ADDED-ASSIGNMENTS that is inconsistent
     with CONSTRAINT-SYSTEM and ADDED-CONSTRAINTS.  Each assignment is represented
     internally as an assignment object.

     A conflict is externalized by CONSISTENT? using EXTRACT-CONFLICT.
     See the documentation strings associated with the defgenerics of these
     two functions for details."))

;;; To Do:
;;; o Elevate this method from state-constraint-system to
;;;   essential-constraint-system.
;;;   - Test for STC and Simple-ILP.
;;;   - Then remove consistent-with? from isat-theory and test.

;;; Check:
;;;  o Confirm that conflict is over the subset of
;;;    added assignments.  Document this fact in all
;;;    methods called.

;;; Fix:
;;; o When conflict is nil, it is interpreted as the current
;;;   state (full assignment) being the conflict.
;;;   Technically, the conflict '() denotes the conflict of empty assignments,
;;;   which means theory is inconsistent for all state assignments.

;;;   If this case can arise, we will need to introduce a keyword,
;;;   such as :current-state, to indicate that the
;;;   returned conflict is the current state.

;;; To Do:
;;;  o Change OpSAT so that it passes in all assignments
;;;    as added-assignments, rather than constraints.
;;;    Make sure that these assignments are passed in
;;;    properly.

;;;  o Reconsider the format of added-assignments
;;;    to be assignment object/truth-value pairs.

;;;  o Change the format of the returned conflict to be more
;;;    amenable to the needs of the caller, and to be
;;;    consistent with the format of the assignments supplied.

;;; o Exploit the concept of :base-constraints-consistent?,
;;;   used in inconsistent-with?, to faciliate conflict extraction
;;;   in consistent-with?
;;;   - Conflict becomes a theory implicant, given that
;;;     base constraints are known to be consistent.
;;;     That is, the conflict is the set of constraints
;;;     outside of base-constraint, that together with
;;;     base constraints it inconsistent.  See Paul Elliott's
;;;     thesis.

;;; Optimization:
;;;   o Before adding each assignment, check if the
;;;     assignment has already been assigned the
;;;     opposite truth value.  If so, then trace the
;;;     support of the assignment to extract a conflict.
;;;     This will be faster than recording the
;;;     assignment and updating the constraints to reflect
;;;     the inconsistency.

(defmethod consistent-with?
    ((constraint-system essential-constraint-system)
     &key
       (added-constraints nil)
       (added-assignments nil)
       (source nil)

       (perform-search? t)
       (save-learned-clauses? nil)

       (return-conflict? t)
       (hybrid-conflict? nil)
       &allow-other-keys)

  "Tests the consistency of the current constraints and
   assignments in CONSTRAINT-SYSTEM, conjoined with
   ADDED-CONSTRAINTS and ADDED-ASSIGNMENTS.

   Returns (values CONSISTENT? CONFLICT).
   CONSISTENT? is true unless CONSTRAINT-SYSTEM
   is proven inconsistent.

   See defgeneric for details."

  (debug-print-progn-for
   :CS
   (unless (and (null added-assignments)
                (null added-constraints))
     (debug-print-for :CS t "Testing consistency of ~A with"
                      constraint-system)
     (unless (null added-assignments)
       (debug-print-for :CS t "  added assignments ~A"
                        added-assignments))
     (unless (null added-constraints)
       (debug-print-for :CS t "  and added constraints ~A."
                        added-constraints))))

  ;; Insert additional constraints and assignments
  (unless (null added-constraints)

    (debug-print-for :CS t "Inserting added constraints ~A."
                     added-constraints)

    (loop for constraint in added-constraints
       do (insert-constraint constraint-system constraint)))

  (unless (null added-assignments)

    (debug-print-for :CS t "Inserting added assignments ~A."
                     added-assignments)
    (assert-assignments! constraint-system source added-assignments))

  ;; Test consistency.

  ;; Conflict is a list of truth valued assignments
  ;; (= ASSIGNMENT TRUTH-VALUE), where truth-value is
  ;; +true+ or +false+, and ASSIGNMENT is an object
  ;; whose proposition description is an sexpression
  ;; (= STATE-VARIABLE VALUE).
  ;;
  ;; Note: CONSISTENT? performs initialize.  Its not needed here.
  ;; (initialize! constraint-system)
  (multiple-value-bind (consistent? conflict)
      (consistent? constraint-system
                   :initialize? T
                   :perform-search? perform-search?
                   :save-learned-clauses? save-learned-clauses?
                   :return-conflict? return-conflict?
                   :hybrid-conflict? hybrid-conflict?)

    ;; Remove the inserted constraints and assignments.
    (unless (null added-constraints)

      (debug-print-for :CS t "Removing added constraints ~A."
                       added-constraints)

      (loop for constraint in added-constraints
         do (remove-constraint constraint-system constraint)))

    (unless (null added-assignments)

      (debug-print-for :CS T "Removing added assignments ~A."
                       added-assignments)

      (unassert-assignments! constraint-system source added-assignments))

    ;; Return the results.
    (values consistent? conflict)))
