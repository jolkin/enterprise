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
;;;          Interface Function: Inconsistent-With?
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric inconsistent-with?
    (constraint-system
     &optional &key added-constraints added-assignments source
                 base-constraints-consistent?
                 perform-search? save-learned-clauses? return-good?
                 &allow-other-keys)

  (:documentation
   "=>  (values CONSISTENT? GOOD)
   Tests the inconsistency of the current constraints and assignments in
   CONSTRAINT-SYSTEM, conjoined with ADDED-CONSTRAINTS and ADDED-ASSIGNMENTS.

   Returns (values INCONSISTENT? GOOD).  INCONSISTENT? is false unless
   CONSTRAINT-SYSTEM is proven inconsistent.  Consistency is checked through
   a combination of inference and search, depending on PERFORM-SEARCH?.
   GOOD is a subset of ADD-ASSIGNMENTS that imply consistency.

   Note that INCONSISTENT-WITH? is an advanced,
   `full-featured' consistency checking routine, which adds
   features, but at the cost of complexity.

   INCONSISTENT? is a basic consistency checking routine, sufficient for most
   needs.  It is also the base function used to implement this routine.

   + GOOD denotes a subset of ADDED-ASSIGNMENTS that ensures consistency
     with CONSTRAINT-SYSTEM and ADDED-CONSTRAINTS.  Each assignment is represented
     internally as an assignment object (see RETURN-GOOD? above for elaboration).

     A GOOD is externalized by CONSISTENT? using EXTRACT-GOOD.
     See the defgeneric of these two functions for details.

   + CONSTRAINT-SYSTEM is an essential-constraint-system object.

   + Each constraint in ADDED-CONSTRAINTS is an essential-constraint object.

   + Each assignment in ADDED-ASSIGNMENTS is a list:
       (VARIABLE-NAME VALUE &optional (TRUTH-VALUE +true+))
     and specifies that assignment (= variable value) has TRUTH-VALUE.

   + SOURCE is an sexpression that indicates the requestor
     of the inconsistency test.

   + If PERFORM-SEARCH? is TRUE, and propagation is consistent,
     then if CONSTRAINT-SYSTEM supports search, continues with a full
     search-based satisfiability test.

   + If BASE-CONSTRAINTS-CONSISTENT? is TRUE,
     then assumes that the inserted assignments are consistent with
     the constraints that exist in CONSTRAINT-SYSTEM prior to ADDED-CONSTRAINTS.

     In this case a GOOD is a subset of the assignments, which
     together with CONSTRAINT-SYSTEM (minus assignments), entail
     ADDED-CONSTRAINTS.

   + If SAVE-LEARNED-CLAUSES? is TRUE, then saves learned conflicts
     between successive invocations, when this functionality is supported.

   + If RETURN-GOOD? is TRUE and consistency is found,
     then returns a GOOD, when CONSTRAINT-SYSTEM supports
     GOOD extraction.

   + Then if BASE-CONSTRAINTS-CONSISTENT? is False,
     and theory can be proven necessarily true by propagation,
     then the GOOD is a subset of ADDED-ASSIGNMENTS that is
     sufficient to guarantee that CONSTRAINT-SYSTEM is satisfied.

   + Else if BASE-CONSTRAINTS-CONSISTENT? is True,
     then the GOOD is a subset of ADDED-ASSIGNMENTS that
     together with CONSTRAINT-SYSTEM entails ADDED-CONSTRAINTS."))


;;; To Do:

;;;  o When implementing conflict-extraction for inconsistent-with?,
;;;    note that the extracted conflict is by default
;;;    the current candidate assignment (denoted nil).
;;;    - Consider denoting the current candidate assignment with
;;;      a keyword, such as :current-candidat.

;;;  o Reconsider the format of added-assignments
;;;     to be assignment-object/truth-value pairs.

;;;  o OpSat should only use added-assignments
;;;    to make assignments, not added-constraints.
;;;    Update the calls from OpSat similar to the
;;;    comments for CONSISTENT-WITH?.

;;;  o Should constraint insertion and removal only be
;;;    triggered by a variable assignment?

;;; Optimization:

;;;  o Note: the following comment was written for consistent-with?
;;;    Optimizing for inconsistent-with?
;;;    will be somewhat different.

;;;     "Before adding each assignment, check if
;;;      the proposition already has the opposite assignment
;;;      and trace the support of the proposition to extract
;;;      a conflict.  This should be much faster than
;;;      recording the assignment and  updating the constraints
;;;      accordingly.

(defmethod inconsistent-with?
    ((constraint-system essential-constraint-system)
     &key
       (added-constraints nil)
       (added-assignments nil)
       (base-constraints-consistent? T)
       (source nil)

       (perform-search? t)
       (save-learned-clauses? nil)

       (return-good? T)
       &allow-other-keys)

  "=>  (values CONSISTENT? GOOD)
   Tests the inconsistency of the current constraints and assignments in
   CONSTRAINT-SYSTEM, conjoined with ADDED-CONSTRAINTS and ADDED-ASSIGNMENTS.

   Returns (values INCONSISTENT? GOOD).  INCONSISTENT? is false unless
   CONSTRAINT-SYSTEM is proven inconsistent.  Consistency is checked through
   a combination of inference and search, depending on PERFORM-SEARCH?.
   GOOD is a subset of ADD-ASSIGNMENTS that imply consistency.

   See the generic method for a description of all parameters."

  (debug-print-progn-for
   :CS
   (unless (and (null added-assignments)
                (null added-constraints))

     (debug-print-for :CS t "Testing inconsistency of ~A with"
                      constraint-system)

     (unless (null added-assignments)
       (debug-print-for :CS t "  added assignments ~A"
                        added-assignments))

     (unless (null added-constraints)
       (debug-print-for :CS t "  and added constraints ~A."
                        added-constraints))))

  ;; Add in the assignments
  (unless (null added-assignments)

    (debug-print-for :CS t "Inserting added assignments ~A."
                     added-assignments)

    (assert-assignments! constraint-system source added-assignments))

  ;; Insert additional constraints
  (cond ((null added-constraints))

        (:otherwise
         (debug-print-for :CS t "Inserting added constraints ~A."
                          added-constraints)

         (loop for constraint in added-constraints
            do (insert-constraint constraint-system constraint))))

  (debug-print-for :CS t "Invoking check for inconsistency." )

  ;; Check inconsistency.
  (multiple-value-bind (inconsistent? good)
      (inconsistent? constraint-system
                     :base-constraints-consistent? base-constraints-consistent?
                     :added-constraints added-constraints

                     :initialize? T
                     :perform-search? perform-search?

                     :save-learned-clauses? save-learned-clauses?
                     :return-good? return-good?)

    ;; Remove the inserted constraints and assignments.
    (unless (null added-constraints)

      (debug-print-for :CS t "Removing added constraints ~A."
                       added-constraints)
      (loop for constraint in added-constraints
         do (remove-constraint constraint-system constraint)))

    (unless (null added-assignments)

      (debug-print-for :CS t "Removing added assignments ~A."
                       added-assignments)
      (unassert-assignments! constraint-system source added-assignments))

    (if inconsistent?
        ;; Inconsistent
        (debug-print-for :CS t "~A is inconsistent." constraint-system)

        ;; Consistent
        (debug-print-for :CS t "~A is consistent." constraint-system))

    ;; Note: A good of '() means that the current
    ;; state is the good.
    (values inconsistent? good)))
