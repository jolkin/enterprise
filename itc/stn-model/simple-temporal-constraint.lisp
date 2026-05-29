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


;;; Fix:
;;; o For STC, move slots associated with relaxation to another class and
;;;   another module/system focussed on STN relaxation - Action item for Peng Yu.
;;;   - checked - The class STC is intended for ONLY specifying a model of a Simple Temporal Constraint
;;;     without any associated inference information.
;;;   - checked - The class is intended as a basic specification for STC's not STC's with preference,
;;;     these would be specified by subclasses of STC.
;;;   - checked - All information associate with relaxation needs to be moved out of this
;;;     object to a separate subclass.

;;; ***********************************************************************
;;;
;;;                Simple Temporal Constraint Object
;;;
;;; ***********************************************************************

;;;   This object holds information about a simple temporal constraint (STC).
;;;   An STC is an interval constraint on the temporal distance between two
;;;   events.  The constraint structure holds information about the constraint,
;;;   including a user-specified source, the start and end events, upper and
;;;   lowerbounds on the duration between events and various
;;;   bookkeeping flags used during propagation and search.

(defclass STC (essential-constraint)

  ((start
    :initarg :start
    :accessor stc-start
    :initform nil
    :documentation
    "START stores the event that starts the simple temporal constraint.")

   (end
    :initarg :end
    :accessor stc-end
    :initform nil
    :documentation
    "END stores the event that ends the simple temporal constraint.")

   (lb
    :initarg :lb
    :accessor stc-lb
    :initform nil
    :documentation
    "LB stores the lower bounds of the simple temporal constraint.")

   (ub
    :initarg :ub
    :accessor stc-ub
    :initform nil
    :documentation
    "UB stores the upper bound of the simple temporal constraint.")

   (d-edges
    :accessor stc-d-edges
    :initform '()
    :documentation
    "A list of two distance edges that encode this constraint."))

  (:documentation
   "This object holds information about a simple temporal constraint.
   The simple temporal constraint specifies interval constraint:
    (end - start) in [lb,ub]"))


;;; To Do:
;;;  o checked - The test (when (string= "STC" (class-name (class-of stc)))
;;;    seems like bad coding style, and will prevent STC from being
;;;    set up properly for other subclasses of STC.  We need to understand
;;;    the rational for this and clean it up.
;;;    - Action item for Peng Yu.

(defmethod initialize-instance :after
    ((STC STC)
     &rest extra-args)

  "Creates a new simple temporal constraint."

  (declare (ignore extra-args))

  ;; Note that this function does not initialize any of the status
  ;; slots of the constraint.  This is performed when the constraint
  ;; is inserted into the constraint-system.
  (let ((constraint-system (constraint-constraint-system stc))
        (edge-type 'd-edge))
    (with-slots (start end ub lb) stc

      (check-legal-bounds! start end lb ub)

      ;; Start and End can be event objects or names.
      ;; - If they are names, replace with event objects.
      ;; - A name is anything that is not an event object.
      (unless (typep start 'event)
        (setq start (get-event start constraint-system)))

      (unless (typep end 'event)
        (setq end (get-event end constraint-system)))

      ;; Create new distance graph edges associated with constraint.

      (when (equal (type-of STC) 'ITC-STC)
        (setf edge-type 'itc-d-edge))

      (make-instance edge-type :start end :end start
                     :ub (b- lb) :constraint stc
                     :calculate-arc-type nil
                     :lower-bound? t)

      (make-instance edge-type :start start :end end
                     :ub ub :constraint stc
                     :calculate-arc-type nil
                     :lower-bound? nil)))
  'T)


;;; Default method defined in mtk-utils/compare.lisp
(defmethod extract-proposition-description
    ((stc STC))

  "Return the proposition description for state-assignment p."

  (with-slots (start end lb ub) stc
    `(STC :start ,(event-name start)
          :end ,(event-name end)
          :lb ,lb
          :ub ,ub)))


;;;            ***   Printing a constraint   ***

(defmethod print-object ((obj stc) stream)
  (with-slots (lb ub start end) obj
    (format stream "(~a,~a)[~a,~a]" start end lb ub)))
