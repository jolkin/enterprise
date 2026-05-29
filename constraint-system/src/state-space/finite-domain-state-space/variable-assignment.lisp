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
;;;                Variable Assignment Objects
;;;
;;; ***********************************************************************

;;; Fix:
;;; o accessor -> reader for variable and value.
(defclass cs-assignment (cs-essential-proposition)

  ((variable
    :initarg :variable
    :accessor cs-assignment-variable
    :documentation "VARIABLE is a finite domain variable object,
                    denoting the variable that is being assigned.")

   (value
    :initarg :value
    :accessor cs-assignment-value
    :documentation "A lisp object, taken from VARIABLE's domain,
                    denoting the value that VARIABLE is assigned."))

  (:documentation
   "cs variable assignment object, representing a variable assignment,
    and the current truth of this assignment."))


;;;   ***
;;;   *** Creating Assignments
;;;   ***

(defmethod setup-variable-name! ((cs-assignment cs-assignment))
  "=> Called for effect.
   Sets the NAME slot of the CS-ASSIGNMENT propositional variable
   to be (= VARIABLE-NAME VALUE).

   Performed before the rest of initialize-instance is called.
   Initialize-instance then adds CS-ASSIGNMENT to the variable hashtable,
   as a propositional variable."

  (with-slots (name variable value) cs-assignment
    (setf name (make-assignment :variable-name (cs-variable-name variable)
                                :value value))))


;;;   ***
;;;   *** Printing Assignments
;;;   ***

(defmethod print-object ((obj cs-assignment) stream)

  "=> Called for effect.
   Print expression denoting a cs variable assignment.
   + OBJ is a cs assignment object.
   + STREAM denotes a list stream."

  (with-slots (variable value) obj
    (format stream "~a=~a" variable value)))
