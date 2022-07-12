;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;; Last update: April 7th, 2015.

;;; ***********************************************************************
;;;
;;;                Conditional Variable Assignment Objects
;;;
;;; ***********************************************************************

(defclass cv-assignment (cs-assignment)
  ((constraints
    :initform '()
    :accessor cv-assignment-constraints

    :documentation "Constraints whose activation depends on assignment
                    being assigned *true*; that is, assignment is contained
                    in the guard of constraint."))

  (:documentation
   "Conditional variable assignment object,representing the assignment,
    its current truth, and the constraints it activates."))
