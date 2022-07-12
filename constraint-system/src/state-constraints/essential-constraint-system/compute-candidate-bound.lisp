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

;;; Query Bound with Candidate.

(defgeneric compute-candidate-bound
    (constraint-system cs-candidate &key full-consistency? &allow-other-keys)
  (:documentation
   "=> (VALUES BOUND).
   Given a CONSTRAINT-SYSTEM with CS-CANDIDATE
   + Compute the bound on the lowest cost allowed
given the constraints implied by the candidate."))


(defmethod compute-candidate-bound
    ((constraint-system essential-state-constraint-system) cs-candidate
     &key (full-consistency? nil) &allow-other-keys)

  "=> (VALUES BOUND).
   See defgeneric for details."

  (declare (ignore full-consistency? constraint-system cs-candidate))

  0)

(defgeneric compute-candidate-cost
    (constraint-system cs-candidate &key full-consistency? &allow-other-keys)
  (:documentation
   "=> (VALUES BOUND).
   Given a CONSTRAINT-SYSTEM with CS-CANDIDATE
   + Compute the exact cost allowed
given the constraints implied by the candidate."))


(defmethod compute-candidate-cost
    ((constraint-system essential-state-constraint-system) cs-candidate
     &key (full-consistency? nil) &allow-other-keys)

  "=> (VALUES BOUND).
   See defgeneric for details."

  (declare (ignore full-consistency? constraint-system cs-candidate))

  0)
