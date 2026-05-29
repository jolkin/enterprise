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
;;;     Check Proposition Description for a CS State Space
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Fold into cangen/state-space.

;;; Fix:
;;; o This produces a warning when propositional symbols are undeclared.
;;;   - Provide a means to turn on and off error checking.
(defmethod check-proposition-description?
    ((state-space cs-state-space) proposition-description
     &key allow-objects? &allow-other-keys)

  "=> T or NIL.
   Checks that PROPOSITION-DESCRIPTION describes
   atomic proposition or a valid assignment to a
   defined state variable of STATE-SPACE.
   Returns T if valid, otherwise nil.

   See defgeneric for details."

  (cond ((check-cs-assignment-description? state-space proposition-description
                                           :allow-objects? allow-objects?)

         ;; Denotes a valid state-assignment object.
         (values T))

        (:otherwise

         (call-next-method))))
