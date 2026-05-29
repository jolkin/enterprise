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
;;;                Conditional State Space Objects
;;;
;;; ***********************************************************************

;;;   A Conditional State Space defines a set of conditional variables
;;;   for a guarded CSP, which is a restricted form of a conditional CSP.

;;; To Do:
;;; o Merge state spaces for constraint-system and cangen conflict-store.

(defclass conditional-state-space (cs-state-space)

  ((default-variable-type-name :initform :conditional))

  (:documentation
   "A state space object definining the variables that appear in the guarded
    of a conditional CSP."))


;;;   ***
;;;   *** Variable Type Class
;;;   ***

(defmethod variable-type-class ((state-space conditional-state-space)
                                (variable-type-name (eql :conditional)))

  "Variable class for the variable type named :CONDITIONAL
   See generic function's documentation string. "

  +conditional-variable-class+)
