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
;;;                State Space Essential Proposition Objects
;;;
;;; ***********************************************************************

;;; Fix:
;;; o ss-* -> cs-*
;;; o essential-* -> cs-essential-*, for all essential classes.
(defclass cs-essential-proposition (cs-essential-variable)

  ((name
    :initarg :description) ;; Treat name and description as synonyms.

   (truth-value
    :initform +none+
    :accessor cs-proposition-truth-value
    :documentation "The current truth of PROPOSITION.
                    Its possible values are +TRUE+, +FALSE+, or +NONE+.
                    +NONE+ corresponds to the truth value being unassigned."))

  (:documentation
   "Propositional variable object, representing
    a proposition and its current truth assignment."))

(defgeneric cs-proposition-description (proposition)
  (:documentation
   "=> SEXP
   Returns sexpression describing PROPOSITION."))

(defmethod cs-proposition-description ((proposition cs-essential-proposition))
  "=> SEXP
   Returns sexpression describing PROPOSITION."
  (cs-variable-name proposition))

;;;   ***
;;;   *** Testing Assignment Truth
;;;   ***

(defgeneric assigned? (proposition)
  (:documentation
   "=> T or nil.
    Returns True iff PROPOSITION is currently assigned a truth value.
    + PROPOSITION is an proposition object."))

(defmethod assigned? ((proposition cs-essential-proposition))

  "=> T or nil.
   Returns True iff PROPOSITION is currently assigned
   a truth value.
   + PROPOSITION is a cs assignment object."

  (not (eql (cs-proposition-truth-value proposition)
            +none+)))


;;; ***************************************************************************
;;;
;;; *** Proposition's Description
;;;
;;; ***************************************************************************

;;; The default method is defined in mtk-utils/compare.lisp.
;;; Used by test functions to compare solutions.
(defmethod extract-proposition-description ((p cs-essential-proposition))

  "Return the proposition description for proposition p."

  (cs-proposition-description p))
