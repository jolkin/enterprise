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

(defgeneric new-proposition (state-space-or-constraint-system &rest proposition-description
                             &key description source &allow-other-keys)
  (:documentation
   "=> proposition object.
    Creates a new propositional variable for STATE-SPACE-OR-CONSTRAINT-SYSTEM,
    which is described by DESCRIPTION, and whose source is SOURCE.

    + STATE-SPACE-OR-CONSTRAINT-SYSTEM is either an essential-state-space
      or essential-state-constraint-system object.
      + with a  VARIABLE-TYPE-CLASS method defined for the :PROPOSITION variable-type.

    + PROPOSITION-DESCRIPTION is a keyword / value property list,
      that specifies parameters of the proposition to be instantiated,
      including the following:

      + DESCRIPTION is any sexp, used to describe proposition.

      + SOURCE is any sexp, denoting the creator of the proposition.

     This function returns the newly created propositional variable."))

(defmethod new-proposition
    ((state-space cs-propositional-state-space) &key description (source nil) &allow-other-keys)

  "=> cs-essential-proposition object.
   Returns a proposition object for DESCRIPTION in STATE-SPACE.
   See defgeneric for details."

  (new-variable state-space
                :name description
                :type :proposition
                :source source))
