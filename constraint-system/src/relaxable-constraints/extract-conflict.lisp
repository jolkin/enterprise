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
;;;     1)      Returning A Single Minimal Conflict
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric conflict-of-constraints (constraint-system constraints &key method)
  (:documentation "=> minimal conflict.
                   + CONSTRAINTS is a list of constraint objects.
                   Returns a minimal CONFLICT of CONSTRAINTS;
                   that is, a subset of CONSTRAINTS such that
                   no proper subset of CONFLICT is inconsistent.

                   + Method is the method used to extract the conflict.
                    :rePlayXplain - The method presented on slide 77,
                    `Computing Explanations in Problem Solving,'
                    Sullivan and Junker IJCAI09 Tutorial." ))

;;; To Do:
;;; o Modify to handle a base set of constraints.
;;;   All constraints within the base must appear in the returned conflict.
(defmethod conflict-of-constraints
    ((constraint-system relaxable-constraint-system)
     constraints &key (method :rePlayXplain))

  "=> minimal conflict.
   Let CONSTRAINTS be a list of constraint objects.
   Returns a minimal CONFLICT of CONSTRAINTS;
           that is, a subset of CONSTRAINTS such that
           no proper subset of CONFLICT is inconsistent.

   Method is the method used to extract the conflict.
        :rePlayXplain - The method presented on slide 77,
           `Computing Explanations in Problem Solving,'
            Sullivan and Junker IJCAI09 Tutorial."

  (case method

    (:rePlayXplain
     (rePlayXplain constraint-system constraints))

    (otherwise
     (error "Method ~a for conflict-of-constraints is not supported.
           for constraint-system ~a and constraints ~a."
            method constraint-system constraints))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                rePlayXplain
;;;
;;;   Returns a single minimal conflict,
;;;   using an algorithm that repeatedly extends
;;;   a candidate until it conflicts.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric rePlayXplain
    (constraint-system Constraints)

  (:documentation "=> conflict.
                   + CONSTRAINTS is a list of inconsistent constraint objects.
                   Returns a minimal CONFLICT of CONSTRAINTS;
                   that is, a subset of CONSTRAINTS such that
                   no proper subset of CONFLICT is inconsistent.
                   Flags an error if constraints are consistent."))

;;; From Slide 77, "Computing Explanations in Problem Solving,"
;;; Sullivan and Junker IJCAI09 Tutorial.

;;; To Do:
;;; o Modify to handle a base set of constraints.
;;;   All constraints within the base must appear in the returned conflict.
(defmethod rePlayXplain
    ((constraint-system relaxable-constraint-system)
     constraints)

  "Let CONSTRAINTS be a list of inconsistent constraint objects.
   Returns a minimal CONFLICT of CONSTRAINTS;
           that is, a subset of CONSTRAINTS such that
           no proper subset of CONFLICT is inconsistent.
   Flags an error if constraints are consistent."

  (debug-print-for :cs t " Extracting minimal conflict via rePlayXplain for ~%~s"
                   constraints)

  (when (consistent-constraints? constraint-system constraints)

    (error "Constraints ~s should be inconsistent, but are consistent."
           constraints))

  (debug-print-for :cs t " Start with () and add constraints until inconsistent.")
  (loop with minimal-conflict = '()

     for
     ;; Discover elements of minimal conflict, one at a time.
     ;; For each iteration,
     ;; accumulate elements of CONSTRAINTS, in order
     ;; until an inconsistent subset is found.
     ;; This subset (denoted CONFLICT) is a conflict, but might not be minimal.

     ;; However, the last element added to CONFLICT must be part of the
     ;; MINIMAL-CONFLICT, since this last element resulted in a
     ;; transition from consistent to inconsistent.
     ;; Add the last element of CONFLICT to MINIMAL-CONFLICT,
     ;; and recurse.

     ;; During successive calls, include the elements of MINIMAL-CONFLICT,
     ;; before adding elements of constraints sequentially.
     c = (loop with conflict = minimal-conflict
            for c2 in constraints
            do (debug-print-for :cs t "   Adding ~a." c2)
              (push c2 conflict)
;;;          (print conflict)
              (debug-print-for :cs t "   Testing consistency.")
            unless (consistent-constraints? constraint-system conflict)
            ;;c2
            return (first conflict))

     do (debug-print-for :cs t "~%   ~a created inconsistency, add to minimal conflict."
                         c)
       (push c minimal-conflict)
       (debug-print-for :cs t "~%   Minimal conflict includes: ~s."
                        minimal-conflict)

       (debug-print-for :cs t " Find next element of conflict.")

     ;; Stop as soon as these accumulated last elements
     ;; are inconsistent.  These form a minimal conflict.
     unless (consistent-constraints? constraint-system minimal-conflict)

     do (debug-print-for :cs t " Minimal conflict = ~a." minimal-conflict)
       (return minimal-conflict)))
