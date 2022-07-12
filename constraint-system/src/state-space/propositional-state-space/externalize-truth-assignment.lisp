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
;;;   External Descriptions of a Proposition's Truth Assignment
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Proposition's Truth Represented as an Assignment Expression
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Used by Extract-Conflict.

;;; Fix:
;;; o Make sure that propositions and assignments are externalized to the form
;;;   expected by Cangen, OpSat and Isat.
;;;   - External Form may be a misnomer.  An assignment expression is returned,
;;;     but variable is an object, on a variable name.

;;; o Document external forms.

(defgeneric cs-proposition-to-truth-assignment (proposition)
  (:documentation
   "=> sexpression.
    Returns an assignment expression, denoting the current truth of PROPOSITION.
    + PROPOSITION is a CS state-space essential-proposition object.
    + Returns an assignment expresion:
           (= PROPOSITION <truth-value>)
      where
    + TRUTH-VALUE is the current truth assignment of PROPOSITION.
    + PROPOSITION remains an essential-proposition object in description."))

(defmethod cs-proposition-to-truth-assignment
    ((proposition cs-essential-proposition))

  "=> Sexpression.
   Returns an assignment expression, denoting the current truth of PROPOSITION.
   See defgeneric for details."

  `(= ,proposition
      ,(cs-proposition-truth-value proposition)))


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Proposition's Truth Represented as a Literal Expression
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric cs-proposition-to-literal (proposition)
  (:documentation
   "=> sexpression.
    Returns a literal expression, denoting the current truth of proposition.
    + PROPOSITION is a CS state-space ESSENTIAL-PROPOSITION object.
    + Given a current TRUTH-VALUE assigned to PROPOSITION,
      returns the literal expression:
            <proposition-description>           if truth-value = +true+,
            (not <proposition-description>)     if truth-value = +false+, and
            (unknown <proposition-description>) if truth-value = +none+.
       where
            <proposition-description> ::= an sexp denoting PROPOSITION."))

(defmethod cs-proposition-to-literal
    ((proposition cs-essential-proposition))

  "=> Sexpression.
    Returns a literal expression denoting the current
    truth-value for PROPOSITION.
    See documentation associated with generic function."

  (let ((proposition-description (extract-proposition-description
                                  proposition))
        (truth-value (cs-proposition-truth-value proposition)))

    (cond ((true-value? truth-value)
           proposition-description)

          ((false-value? truth-value)
           (make-negation proposition-description))

          ((unknown-value? truth-value)
           (make-unknown proposition-description))

          (:otherwise
           (error "Expected truth value for proposition ~a, but received ~a."
                  proposition truth-value)))))
