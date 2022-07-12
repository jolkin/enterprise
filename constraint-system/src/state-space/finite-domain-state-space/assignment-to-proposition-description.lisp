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

;;;   ***
;;;   *** Translating Assignment Objects to Proposition Descriptions
;;;   ***

;;; To Do:
;;; o Determine the original purpose of extract-proposition-description, and make sure that its
;;;   implemented correctly throughout all systems.
;;;   - Appears to be used to print objects descriptions, and for compare functions in tests.
;;; o Generalize the name EXTRACT-PROPOSITION-DESCRIPTION, to reflect this purpose.

;;; Note:
;;; o Default method defined in mtk-utils/compare.lisp.
(defmethod extract-proposition-description
    ((assignment cs-assignment))

  "=> assignment object (sexp).
   Returns a description of ASSIGNMENT.
   + ASSIGNMENT is a (finite-domain variable) cs-assignment object.
   + DESCRIPTION is of the form:
      (= <variable-name> <value>)."

  (with-slots (variable value) assignment
    (make-assignment :variable-name (cs-variable-name variable)
                     :value value)))
