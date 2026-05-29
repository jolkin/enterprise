;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2016 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;; Compute constraint relaxations with Candidate.

(defgeneric compute-relaxations-for-candidate
    (constraint-system cs-candidate &key &allow-other-keys)
  (:documentation
   "=> (VALUES t).
   Given a CONSTRAINT-SYSTEM with CS-CANDIDATE
   + Apply the constraint relaxations in it to the constraint system ."))


(defmethod compute-relaxations-for-candidate
    ((constraint-system essential-state-constraint-system) cs-candidate &key &allow-other-keys)

  "=> (VALUES t).
   See defgeneric for details."
  (declare (ignore constraint-system cs-candidate))
  t)


(defgeneric undo-constraint-relaxations
    (constraint-system constraint-relaxations &key &allow-other-keys)
  (:documentation
   "=> (VALUES t).
   Given a CONSTRAINT-SYSTEM with constraint-relaxations
   + Undo the constraint relaxations in it to the constraint system ."))


(defmethod undo-constraint-relaxations
    ((constraint-system essential-state-constraint-system) constraint-relaxations &key &allow-other-keys)

  "=> (VALUES t).
   See defgeneric for details."
  (declare (ignore constraint-system constraint-relaxations))

  t)
