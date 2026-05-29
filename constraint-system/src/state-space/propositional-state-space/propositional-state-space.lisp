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
;;;                CS Propositional State Space Objects
;;;
;;; ***********************************************************************

(defclass cs-propositional-state-space (cs-essential-state-space)

  ((default-variable-type-name :initform :proposition))

  (:documentation "A state-space object that contains a set of
                   propositional variables."))


;;;   ***
;;;   *** Variable Type Class
;;;   ***

(defmethod variable-type-class ((state-space cs-propositional-state-space)
                                (variable-type-name (eql :proposition)))

  "Variable class for the variable type named :PROPOSITION
   See generic function's documentation string. "

  +essential-proposition-class+)
