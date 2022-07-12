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
;;;                CS State Space Objects
;;;
;;; ***********************************************************************

;;; To Do:
;;; o Implement mixed-state-space, to support concurrent search
;;;   over a factored state space.

;;; Fix:
;;; o cs-state-space -> cs-finite-domain-state-space.
(defclass cs-state-space (cs-propositional-state-space)

  ((default-variable-type-name :initform :finite-domain))

  (:documentation "A state-space object that contains a set of
                   finite domain variables and their corresponding domains."))


;;;   ***
;;;   *** Variable Type Class
;;;   ***

(defmethod variable-type-class ((state-space cs-state-space)
                                (variable-type-name (eql :finite-domain)))

  "Variable class for the variable type named :FINITE-DOMAIN.
   See generic function's documentation string. "

  +cs-finite-domain-variable-class+)

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   ***
;;;   *** Retrieving Variable Assignments
;;;   ***
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmacro find-cs-ss-assignment
    (state-space variable-name value)

  "=> cs-assignment object.
   Returns object representing <VARIABLE-NAME,VALUE> assignment in STATE-SPACE.
   If assignment is not defined in STATE-SPACE, then returns NIL.
   + STATE-SPACE is a cs-state-space object.
   + VARIABLE-NAME is an sexpression naming a variable of state-space.
   + VALUE is an sexpression naming a value in VARIABLE-NAME's domain."

  ;; Note: Upon initialization, a cs-assignment
  ;; is added to STATE-SPACE's variable hash table,
  ;; as a propositional variable.
  `(gethash (make-assignment :variable-name ,variable-name
                             :value ,value)
            (cs-ss-variable-ht ,state-space)))
