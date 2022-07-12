;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2015 Brian C. Williams, MIT.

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
;;;                Finite Domain, State Constraint Object
;;;
;;; ***********************************************************************

;;; Fix:
;;; o Think through how state-constraint and propositional-constraint related.
;;;   - Will state-constraint need to be a subclass of propositional-constraint?
;;;     - At the time of writing, propositional-constraint had no associated methods.
(defclass state-constraint (essential-constraint)

  ()

  (:documentation
   "An extension of the essential-constraint class to state constraints
    whose scope includes finited domain variables. "))
