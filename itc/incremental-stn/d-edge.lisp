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
;;;               ITC Distance Graph Edge Object
;;;
;;; ***********************************************************************

;;; Extends the base d-edge to include consequents for ITC reasoning.

(defclass itc-d-edge (d-edge)
  ((lb-consequent
    :accessor d-edge-lb-consequent
    :initform nil
    :documentation
    "LB-CONSEQUENT stores an event whose lb value is determined from
     distance edge.")

   (ub-consequent
    :accessor d-edge-ub-consequent
    :initform nil
    :documentation
    "UB-CONSEQUENT stores an event whose ub value is determined from
     distance edge.")

   (removed?
    :accessor d-edge-removed?
    ;; Indicate that EDGE starts as removed from network.
    :initform T
    :documentation
    "True iff DISTANCE EDGE is currently removed from its simple temporal
    network.")))


;;;    ***   Support/Consequent Relation between
;;;          an Event and a Distance Edge   ***

(defgeneric queue-changed-d-edge! (d-edge)
  (:documentation
   "Queues up for propagation an insertion or deletion
    of distance edge D-EDGE.  Only queues if performing
    an incremental update (i.e., an initial propagation
    has been performed)."))

(defmethod queue-changed-d-edge! ((d-edge itc-d-edge))

  "Queues up for propagation an insertion or deletion
   of distance edge D-EDGE.  Only queues if performing
   an incremental update (i.e., an initial propagation
   has been performed)."

  (let ((stn (constraint-constraint-system (d-edge-constraint d-edge))))
    (when (stn-ub-consistency-checked? STN)

      ;; Queue only if consistency has been checked,
      ;; hence were performing incremental updates.
      (let ((x (d-edge-start d-edge))
            (y (d-edge-end d-edge)))

        (let ((event-pair (find-event-pair x y STN)))

          (when (null event-pair)

            (error "An event pair object doesn't exist for d-edge ~a"
                   d-edge))

          (queue-changed-event-pair! event-pair STN)

          T)))))

(defmacro event-has-lb-support? (event)

  "True if event has a distance edge supporting
   the derivation of its lower bound value."

  `(not (eql (event-lb-support ,event) ,+unknown+)))

(defmacro event-has-ub-support? (event)

  "True if event has a distance edge supporting
   the derivation of its upper bound value."

  `(not (eql (event-ub-support ,event) ,+unknown+)))

(defmacro d-edge-has-lb-consequent? (edge)

  "True if distance EDGE is used to support the lower
   bound value of its END."

  `(not (eql (d-edge-lb-consequent ,edge) ,+unknown+)))

(defmacro d-edge-has-ub-consequent? (edge)

  "True if distance EDGE is used to support the upper
   bound value of its END."

  `(not (eql (d-edge-ub-consequent ,edge) ,+unknown+)))

;;; The following eight macros allow the implementation of
;;; the support/consequent relation to be modified
;;; in a transparent manner.

(defmacro set-lb-support-relation! (event d-edge)

  "Record that EVENT was assigned its lower bound value
   based on D-EDGE, hence EVENT is a lower bound
   consequence of D-EDGE and D-EDGE lower bound
   supports EVENT."

  `(progn
     (setf (event-lb-support ,event) ,d-edge)
     (setf (d-edge-lb-consequent ,d-edge) ,event)))

(defmacro set-ub-support-relation! (event d-edge)

  "Record that EVENT was assigned its upper bound value
   based on D-EDGE, hence EVENT is an upper bound
   consequence of D-EDGE and D-EDGE upper bound
   supports EVENT."

  `(progn
     (set-parent ,event ,d-edge)
     (setf (d-edge-ub-consequent ,d-edge) ,event)
     t))

(defmacro clear-event-lb-support! (event)

  "Clear any edge recorded as supporting the lower
   bound value of EVENT."

  `(setf (event-lb-support ,event) ,+unknown+))

;;; FIX:
;;; o Did Andrew Yi Huang change this to remove-parent,
;;;   rather than `(setf (event-ub-support ,event) ,+unknown+)?
;;;   Does this behave correctly?  This is not good coding style.
(defmacro clear-event-ub-support! (event)

  "Clear any edge recorded as supporting the upper
   bound value of EVENT."

  `(remove-parent ,event))

(defmacro clear-d-edge-lb-consequent! (edge)

  "Clears any event record as the lower bound
   consequence of distance EDGE."

  `(setf (d-edge-lb-consequent ,edge) ,+unknown+))

(defmacro clear-d-edge-ub-consequent! (edge)

  "Clears any event record as the upper bound
   consequence of distance EDGE."

  `(setf (d-edge-ub-consequent ,edge) ,+unknown+))

(defmacro clear-lb-support-relation! (event d-edge)

  "Clear record that D-EDGE supports the lower bound
   value of EVENT, and that EVENT is a lower bound
   consequent of D-EDGE."

  `(progn
     (clear-event-lb-support! ,event)
     (clear-d-edge-lb-consequent! ,d-edge)
     T))

(defmacro clear-ub-support-relation! (event d-edge)

  "Clear record that D-EDGE supports the upper bound
   value of EVENT, and that EVENT is an upper bound
   consequent of D-EDGE."

  `(progn
     (clear-event-ub-support! ,event)
     (clear-d-edge-ub-consequent! ,d-edge)
     T))


;;; ***********************************************************************
;;;
;;; *** Operating on Distance Edges of a Network
;;;
;;; ***********************************************************************

(defmacro do-inserted-d-edges ((d-edge d-edges) &body body)

  "Executes BODY with D-EDGE bound to each d-edge in D-EDGES
   that is inserted in SOME network.  Behaves exactly like dolist.
   Presumes that the caller only provides distance edges that are
   relevant to the current network(s) of interest."

  `(dolist (,d-edge ,d-edges)
     (unless (d-edge-removed? ,d-edge)
       ,@body)))
