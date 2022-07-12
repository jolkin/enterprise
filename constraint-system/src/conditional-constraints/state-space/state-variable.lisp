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

;;; To Do:
;;; o Guarded Variables:
;;;   - We support constraints activated by variables,
;;;     but variables CAN NOT be activated by other variables themselves.
;;;   - Hence these are not conditional variables in the traditional CCSP sense.
;;;   - We will need conditional variables when we merge variables from the
;;;     the constraint system with variables from the candidate generators.


;;; ***********************************************************************
;;;
;;;                Conditional Variable Objects
;;;
;;; ***********************************************************************

(defclass conditional-variable (cs-finite-domain-variable)
  ((assignment-type :initform +conditional-variable-assignment-class+))
  (:documentation "Conditional variable object, holding information
                   associated with a conditional variable."))
