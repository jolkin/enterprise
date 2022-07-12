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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;     Check Proposition Description for a Propositional State Space
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric check-proposition-description?
    (state-space proposition-description
     &key allow-objects? &allow-other-keys)
  (:documentation
   "=> T or NIL.
   Checks that PROPOSITION-DESCRIPTION describes a valid
   proposition defined in STATE-SPACE.
   + If ALLOW-OBJECTS?, then proposition or its elements may be objects.
   + STATE-SPACE is an essential-state-space object that supports propositions.
   + <PROPOSITION-DESCRIPTION> := <SEXPRESSION> | <PROPOSITION-OBJECT>.
     <SEXPRESSION> denotes a declared proposition of STATE-SPACE.
     <PROPOSITION-OBJECT> is a proposition object of STATE-SPACE.
   + Warns if description is invalid."))

(defmethod check-proposition-description?

    ((state-space cs-propositional-state-space) proposition-description
     &key allow-objects? &allow-other-keys)

  "=> T or NIL.
   Checks that PROPOSITION-DESCRIPTION describes a valid
   proposition defined in STATE-SPACE.

   See documentation string associated with defgeneric."

  (cond ((typep proposition-description +essential-proposition-class+)

         ;; Its a proposition-object.
         (cond (allow-objects?
                (values T))

               (:otherwise
                (warn "Proposition object ~a provided in place of proposition description."
                      proposition-description)

                (values nil))))

        ((find-cs-ss-variable state-space proposition-description)

         ;; Its a proposition description for a defined proposition.
         (values T))

        (:otherwise

         (warn "~A is not a proposition description for a defined proposition of ~a."
               proposition-description state-space)

         (values nil))))
