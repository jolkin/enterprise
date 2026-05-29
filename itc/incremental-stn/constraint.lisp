;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)

;;; ***********************************************************************
;;;
;;;                ITC Simple Temporal Constraint Object
;;;
;;; ***********************************************************************

(defclass ITC-STC (conditional-constraint relaxable-STC)
  ()
  (:documentation
   "An extension of the base STC class to include slots for ITC reasoning
    and guard conditions over state variables, used to activate and deactivate
    constraints."))

(defmethod initialize-instance :after
    ((ITC-STC ITC-STC)
     &rest extra-args)

  "Creates a new simple temporal constraint, used to perform
   incremental temporal consistency.  Constraints include guard
   conditions over state variables, which are used to activate
   and deactivate these constraints."

  (declare (ignore extra-args))

  ;; Initialize STC for propagation.
  (stc-initialize! itc-stc)

  'T)

;;;            ***   Printing and Describing a CONSTRAINT   ***

;;; Fix: conditional-constraint-system should offer a similar method.
;; (defmethod print-object ((obj itc-stc) stream)
;;   (with-slots (lb ub start end guard) obj
;;  (call-next-method)
;;  (unless (eql guard +true+)
;;    (format stream "<-~a" guard))))

;;; Fix:
;;; o In Conditional-CS, make guard a class, then replace
;;;   cs::extract-proposition-description-for-guard with
;;;   extract-proposition-description

;;; Default method defined in mtk-utils/compare.lisp
(defmethod extract-proposition-description
    ((stc ITC-STC))

  "Return the proposition description for state-assignment p."

  (with-slots (start end lb ub) stc
    (let ((guard (constraint-guard STC)))
      `(ITC-STC :start ,(event-name start)
                :end ,(event-name end)
                :lb ,lb
                :ub ,ub
                :guard ,(cs::extract-proposition-description-for-guard guard)))))


;;;      ***   Constraint Activity   ***

(defgeneric stc-active? (stc)
  (:documentation
   "Returns true if STC should actively
   hold in its STN."))

(defmethod stc-active? ((stc itc-stc))

  "Returns true if STC should actively
   hold in its STN."
  (active? stc))
