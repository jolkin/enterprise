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
;;;     2)      Returning A Single Preferred
;;;               Conflict or Relaxation
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                preferred-conflict-of-constraints
;;;
;;;   Returns the most preferred minimal conflict,
;;;   using a sequential two pass algorithm.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric preferred-conflict-of-constraints
    (constraint-system ordered-constraints &key method Base-Constraints)
  (:documentation "Let ORDERED-CONSTRAINTS and BASE-CONSTRAINTS be lists of constraint objects, where
                   BASE-CONSTRAINTS + ORDERED-CONSTRAINTS is inconsisent,
                   BASE-CONSTRAINTS typically denotes a set of consistent constraints, and
                   ORDERED-CONSTRAINTS denotes a preference order on constraints,
                   from most to least preferred.

                   Method is the method used to extract the conflict.

                  :PreferredConflict - The method presented on slide 93,
                     `Computing Explanations in Problem Solving,'
                     Sullivan and Junker IJCAI09 Tutorial.
                     Note: This doesn't yet support BASE-CONSTRAINTS constraints.

                  :LexQuicXplain - Divide an conquer method based on QuickSort.
                     The QuickXplain Algorithm, by Ulrich Junker.
                     `Quickxplain: Preferred explanations and relaxations
                     for over-constrained problems.' In AAAI, pages 167-172, 2004.

                  Returns the minimal conflict of BASE-CONSTRAINTS + ORDERED-CONSTRAINTS.
                  This is the lexicographically most preferred amongst all
                  minimal conflicts, that is, the one that maximizes the
                  selection of more preferred constraints." ))

(defmethod preferred-conflict-of-constraints
    ((constraint-system relaxable-constraint-system)
     ordered-constraints &key (method :LexQuicXplain) (Base-Constraints '()))

  "Let ORDERED-CONSTRAINTS and BASE-CONSTRAINTS be lists of constraint objects, where
    BASE-CONSTRAINTS + ORDERED-CONSTRAINTS is inconsisent,
    BASE-CONSTRAINTS typically denotes a set of consistent constraints, and
    ORDERED-CONSTRAINTS denotes a preference order on constraints,
      from most to least preferred.

   Method is the method used to extract the conflict.

     :PreferredConflict - The method presented on slide 93,
        `Computing Explanations in Problem Solving,'
         Sullivan and Junker IJCAI09 Tutorial.
         Note: This doesn't yet support BASE-CONSTRAINTS constraints.

     :LexQuicXplain - Divide and conquer method based on QuickSort.
         The QuickXplain Algorithm, by Ulrich Junker.
         `Quickxplain: Preferred explanations and relaxations
         for over-constrained problems.' In AAAI, pages 167-172, 2004.

   Returns the minimal conflict of BASE-CONSTRAINTS + ORDERED-CONSTRAINTS.
      This is the lexicographically most preferred amongst all
      minimal conflicts, that is, the one that maximizes the
      selection of more preferred constraints."

  (case method

    (:PreferredConflict
     (PreferredConflict constraint-system ordered-constraints base-constraints))

    (:LexQuicXplain
     (LexQuicXplain constraint-system ordered-constraints base-constraints))

    (otherwise
     (error "Method ~a for preferred-conflict-of-constraints is not supported.
           for constraint-system ~a and constraints ~a."
            method constraint-system ordered-constraints))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                PreferredConflict
;;;
;;;   Returns the most preferred minimal conflict,
;;;   using a serial two pass algorithm.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric PreferredConflict
    (constraint-system ordered-constraints &optional base-constraints)
  (:documentation "Let ORDERED-CONSTRAINTS and BASE-CONSTRAINTS be lists of constraint objects, where
                   BASE-CONSTRAINTS + ORDERED-CONSTRAINTS is inconsisent,
                   BASE-CONSTRAINTS typically denotes a set of consistent constraints, and
                   ORDERED-CONSTRAINTS denotes a preference order on constraints,
                   from most to least preferred.

                   Returns the minimal conflict of BASE-CONSTRAINTS + ORDERED-CONSTRAINTS.
                   This is the lexicographically most preferred amongst all
                   minimal conflicts, that is, the one that maximizes the
                   selection of more preferred constraints.

                   Note:  Base-Constraints is not currently supported.  A non-nil Base-Constraints will
                   result in an error.  Use LexQuicXplain instead."))

;;; From Slide 93, "Computing Explanations in Problem Solving,"
;;; Sullivan and Junker IJCAI09 Tutorial.

;;; To Do:
;;; o Modify to handle a base set of constraints.
;;;   All constraints within the base must appear in the returned conflict.
(defmethod PreferredConflict
    ((constraint-system relaxable-constraint-system)
     Ordered-Constraints &optional (Base-Constraints '()))

  "Let ORDERED-CONSTRAINTS and BASE-CONSTRAINTS be lists of constraint objects, where
    BASE-CONSTRAINTS + ORDERED-CONSTRAINTS is inconsisent,
    BASE-CONSTRAINTS typically denotes a set of consistent constraints, and
    ORDERED-CONSTRAINTS denotes a preference order on constraints,
      from most to least preferred.

   Returns the minimal conflict of BASE-CONSTRAINTS + ORDERED-CONSTRAINTS.
      This is the lexicographically most preferred amongst all
      minimal conflicts, that is, the one that maximizes the
      selection of more preferred constraints.

   Note:  Base-Constraints is not currently supported.  A non-nil Base-Constraints will
   result in an error.  Use LexQuicXplain instead."

  (unless (null base-constraints)
    (error
     "Base constraints not yet supported by PreferredConflict, use LexQuicXplain."))

  ;; 1) Add constraints from ORDERED-CONSTRAINTS, from most to least preferred
  ;;    until inconsistent.
  (let ((candidate-conflict'()))
    ;; Candidate-conflict is a list of constraints,
    ;;    ordered from least to most preferred,
    ;;    such that the set of constraints is inconsistent.

    (loop for c in ordered-constraints
       do (push c candidate-conflict)
       until (not (consistent-constraints? constraint-system candidate-conflict)))

    ;; 2) Remove constraints from least to most preferred,
    ;;    leaving the constraint out if inconsistency is maintained.
    (let ((candidate-conflict2 (copy-list candidate-conflict)))

      (loop for c in candidate-conflict
         unless (consistent-constraints-without?
                 constraint-system c candidate-conflict2)
         do (setf candidate-conflict2
                  (delete c candidate-conflict2)))

      ;; candidate-conflict2 is a minimal conflict
      ;; order from least to most preferred.

      ;; Return minimal conflict in order of most to least preferred.
      (nreverse candidate-conflict2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                LexQuicXplain
;;;
;;;   Returns the most preferred minimal conflict,
;;;   using a quicksort style algorithm (like QuickExplain).
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric LexQuicXplain
    (constraint-system ordered-constraints &optional base-constraints)
  (:documentation "Let ORDERED-CONSTRAINTS and BASE-CONSTRAINTS be lists of constraint objects, where
                   + BASE-CONSTRAINTS + ORDERED-CONSTRAINTS is inconsisent,
                   + BASE-CONSTRAINTS typically denotes a set of consistent constraints, and
                   + ORDERED-CONSTRAINTS denotes a preference order on constraints,
                     from most to least preferred.

                   Returns the minimal conflict of BASE-CONSTRAINTS + ORDERED-CONSTRAINTS.
                   This is the lexicographically most preferred amongst all
                   minimal conflicts, that is, the one that maximizes the
                   selection of more preferred constraints."))

;;; From Slide 96, Computing Explanations in Problem Solving,"
;;; Sullivan and Junker IJCAI09 Tutorial.
;;; Called LeXplain in the tutorial, but renamed LexQuicXplain here
;;; to make explicit the connection to QuicXplain.

;;; QuickXplain Algorithm, by
;;; Ulrich Junker. "Quickxplain: Preferred explanations and relaxations
;;; for over-constrained problems." In AAAI, pages 167-172, 2004.
(defmethod LexQuicXplain
    ((constraint-system relaxable-constraint-system)
     Ordered-Constraints &optional (Base-Constraints '()))

  "Let ORDERED-CONSTRAINTS and BASE-CONSTRAINTS be lists of constraint objects, where
    BASE-CONSTRAINTS + ORDERED-CONSTRAINTS is inconsisent,
    BASE-CONSTRAINTS typically denotes a set of consistent constraints, and
    ORDERED-CONSTRAINTS denotes a preference order on constraints,
      from most to least preferred.

   Returns the minimal conflict of BASE-CONSTRAINTS + ORDERED-CONSTRAINTS.
      This is the lexicographically most preferred amongst all
      minimal conflicts, that is, the one that maximizes the
      selection of more preferred constraints."

  (cond ((not (consistent-constraints? constraint-system Base-Constraints))
         nil)

        ((singleton? Ordered-Constraints)
         Ordered-Constraints)

        (:otherwise

         (multiple-value-bind (Ca Cb)
             (split-constraints ordered-constraints)

           (let* ((E2 (LexQuicXplain
                       constraint-system Cb (union-disjoint-constraints Base-Constraints Ca)))
                  (E1 (LeXQuicXplain
                       constraint-system Ca (union-disjoint-constraints Base-Constraints E2)))
                  (E3 (union-disjoint-constraints E1 E2)))
;;;      (print E3)
             E3)))))
