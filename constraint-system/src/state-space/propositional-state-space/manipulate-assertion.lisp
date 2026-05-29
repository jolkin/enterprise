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

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Generic Proposition Assertion
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Change from optional to keyword arguments.
(defgeneric assert!
    (state-space proposition &optional truth-value source)
  (:documentation
   "=> Called for effect.
    Asserts PROPOSITION to be TRUTH-VALUE in STATE-SPACE based on SOURCE.
    + STATE-SPACE is a cs-state-space object.
    + PROPOSITION is an essential-proposition object,
      in STATE-SPACE, indicating the truth of a statement.
    + TRUTH-VALUE is one of +true+ or +false+,
      indicating the truth of PROPOSITION.
    + SOURCE is an sexpression, indicating the source
      of this assertion."))

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Interface: Generic Unassert Value of Variable.
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Change from optional to keyword arguments.
(defgeneric unassert!
    (state-space proposition &optional truth-value source)
  (:documentation "=> Called for effect.
                   Removes assertion of PROPOSITION to be truth-value in STATE-SPACE based on SOURCE.
                   + STATE-SPACE is a cs-state-space object.
                   + PROPOSITION is an essential-proposition variable object of
                     STATE-SPACE, indicating the truth of a statement.
                   + TRUTH-VALUE is one of +true+ or +false+,
                     indicating the truth of PROPOSITION.
                   + SOURCE is an sexpression, indicating the source
                     of this assertion."))

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Implementation: Ading a Single Assertion
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Change from optional to keyword arguements.

;;; Fix:
;;; o Incorrectly flags an error when inference assigns a proposition,
;;;   AND that value is asserted.  Also may be a problem when the negation
;;;   is asserted, producing a conflict.  How did ISAT handle this before?
(defmethod assert! :before
    ((SS cs-propositional-state-space)(proposition cs-essential-proposition)
     &optional (truth-value +true+) (source nil))

  "=> Called for effect.
   Asserts that PROPOSITION is TRUTH-VALUE in SS based on SOURCE.
   See documentation string associated with generic function."

  (debug-print-for :CS t "Asserting ~A as ~A in ~A, by ~A."
                   proposition truth-value SS source)

  (unless (truth-value? truth-value)
    (error "Invalid truth value ~a specified when asserting ~a."
           truth-value proposition))

  (check-assert! SS proposition truth-value))

(defmethod assert!
    ((SS cs-propositional-state-space)(proposition cs-essential-proposition)
     &optional (truth-value +true+) (source nil))

  "=> Called for effect.
   Asserts that PROPOSITION is TRUTH-VALUE in SS based on SOURCE.
   See documentation string associated with generic function."

  (setf (cs-proposition-truth-value proposition)
        truth-value)

  ;; Propagate the effects of assigning proposition.

  (cond ((true-value? truth-value)

         (added-true! proposition :source source))

        (:otherwise

         (added-false! proposition :source source)))

  'T)

(defgeneric check-assert! (SS proposition truth-value)
  (:documentation
   "=> Called for effect.
   Flags error if TRUTH-VALUE can not be assigned to PROPOSITION.
   + PROPOSITION is a propositional variable.
   + TRUTH-VALUE is one of +true+, +false+ or +none+."))

(defmethod check-assert! ((SS cs-propositional-state-space)
                          (proposition cs-essential-proposition)
                          truth-value)
  "=> Called for effect.
   Flags error if TRUTH-VALUE can not be assigned to PROPOSITION.
   + PROPOSITION is a propositional variable.
   + TRUTH-VALUE is one of +true+, +false+ or +none+."

  (declare (ignore truth-value))

  (when (assigned? proposition)
    (error "Can't assert proposition ~a, already ~a."
           proposition (cs-proposition-truth-value proposition))))

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Implementation: Removing a Single Assertion
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;;; o Change from optional to keyword arguements.
(defmethod unassert! :before
    ((SS cs-propositional-state-space)(proposition cs-essential-proposition)
     &optional (truth-value +true+) (source nil))

  "=> Called for effect.
   Remove TRUTH-VALUE for PROPOSITION from SS based on SOURCE.
   See documentation string associate with generic function."

  (debug-print-for :CS t "Removing assertion ~A as ~A in ~A, by ~A."
                   proposition truth-value SS source)

  (unless (truth-value? truth-value)

    (error "Invalid truth value ~a, when removing assertion of ~a."
           truth-value proposition))

  (check-unassert! SS proposition truth-value))

(defmethod unassert!
    ((SS cs-propositional-state-space)(proposition cs-essential-proposition)
     &optional (truth-value +true+) (source nil))

  "=> Called for effect.
   Remove TRUTH-VALUE for PROPOSITION from SS based on SOURCE.
   See documentation string associate with generic function."

  (declare (ignore truth-value))

  (let ((old-tv (cs-proposition-truth-value proposition)))

    (cond ((true-value? old-tv)

           (removed-true! proposition :source source))

          (:otherwise

           (removed-false! proposition :source source)))

    (setf (cs-proposition-truth-value proposition)
          +none+)))

(defgeneric check-unassert! (SS proposition truth-value)
  (:documentation
   "=> Called for effect.
   Flags error if TRUTH-VALUE can not be removed from PROPOSITION.
   + PROPOSITION is a propositional variable.
   + TRUTH-VALUE is one of +true+, +false+ or +none+."))

(defmethod check-unassert! ((SS cs-propositional-state-space)
                            (proposition cs-essential-proposition)
                            truth-value)
  "=> Called for effect.
   Flags error if TRUTH-VALUE can not be removed from PROPOSITION.
   + PROPOSITION is a propositional variable.
   + TRUTH-VALUE is one of +true+, +false+ or +none+."

  (unless (assigned? proposition)

    (error "Can't unassign ~a, not assigned." proposition))

  (let ((old-tv (cs-proposition-truth-value proposition)))

    (unless (eql truth-value old-tv)

      (error "Unasserted truth value ~a does not agree with current value ~a for ~a."
             old-tv truth-value proposition))))
