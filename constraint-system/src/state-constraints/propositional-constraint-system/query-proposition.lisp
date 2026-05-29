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

;;; ***********************************************************************
;;;
;;; Querying the Truth Assignment, Support and Consequences of Propositions
;;;
;;; ***********************************************************************

;;; The following routines check to ensure that propagation is up to date
;;; when answering the query.

;;; o Looking up the Truth and Support of Propositions

;;;   TRUTH-VALUE PROPOSITION
;;;
;;;     Returns truth value of proposition,
;;;     derived through propagation on proposition's theory.

;;;   SUPPORT PROPOSITION THEORY
;;;
;;;     Returns constraint used during propagation
;;;     to determine the truth assignment to proposition.

;;;   CONSEQUENCES PROPOSITION
;;;
;;;     Returns constraints that contain PROPOSITION and are used to
;;;     support (derive) the truth of another proposition.

;;; *****************************
;;;
;;; Proposition's Truth Assignment
;;;
;;; *****************************

;;; To Do:
;;; o For TRUTH-VALUE, SUPPORT and CONSEQUENCES,
;;;   Call a generic propagate! method, followed by generic lookup methods.
;;;   - Look at TMS method implementations as an example.
(defgeneric truth-value (proposition)
  (:documentation
   "=> +true+ or +false+
    Returns truth value of PROPOSITION, determined
    through propagation  on the THEORY of proposition.
    + PROPOSITION is a proposition object of some theory. "))

(defmethod truth-value ((proposition cs-essential-proposition))

  "=> +true+ or +false+
   Returns truth value of PROPOSITION, determined
   through propagation  on the THEORY of proposition.
   + PROPOSITION is a proposition object of some theory."

  (values (cs-proposition-truth-value proposition)))


;;; *****************************
;;;
;;; Proposition's Support
;;;
;;; *****************************

(defgeneric support (proposition)
  (:documentation
   "=> constraint object.
    Returns the constraint object that was used during propagation
    to determine the truth assignment to PROPOSITION within THEORY,
    or +GIVEN+, if truth is asserted."))

(defmethod support ((proposition cs-essential-proposition))

  "=> constraint object.
    Returns the constraint object that was used during propagation
    to determine the truth assignment to PROPOSITION within THEORY,
    or +GIVEN+, if truth is asserted."

  (values +given+))

;;; *****************************
;;;
;;; Proposition's Consequences
;;;
;;; *****************************

(defgeneric consequences (proposition)
  (:documentation
   "=> LIST PROPOSITION.
    Returns propositions whose truth is  support by a constraint
    that contains PROPOSITION.  Support is derived
    through propagation."))

(defmethod consequences ((proposition cs-essential-proposition))
  "=> LIST PROPOSITION.
   Returns propositions whose truth is  support by a constraint
   that contains PROPOSITION.  Support is derived through propagation."

  (values '()))
