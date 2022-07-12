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


(defgeneric correct-cs-variable-type?
    (state-space variable)

  (:documentation
   "=> T or NIL.
   Checks that VARIABLE matches
   its declared type in STATE SPACE.
   + STATE-SPACE is a cs-state-space object.
   + VARIABLE is an sexpression."))

;;; To Do:
;;; o Implement a tighter test, which checks that variable
;;;   matches one of the declared types in STATE SPACE.
(defmethod correct-cs-variable-type?
    ((state-space cs-essential-state-space) variable)

  "=> T or NIL.
   Checks that VARIABLE is an instance of a cs variable.
   Note: would like a tighter test, which checks that variable
   matches one of the declared types in STATE SPACE.
   See documentation string associated with defgeneric."

  ;; Confirm that variable is a correct type.
  (typep variable +cs-essential-variable-class+))
