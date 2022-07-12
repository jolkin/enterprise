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
;;;                Distance Graph Edge Object
;;;
;;; ***********************************************************************

;;;   This object holds information about an edge of the distance graph of STC.
;;;   An edge is a weighted edge between x and y, with weight c, such that
;;;   x-y < c.  The edge structure holds information about the edge,
;;;   including a user-specified source, the start and end events, edge
;;;   weight and various bookkeeping flags used during propagation and search.

(defclass d-edge ()

  ;; START and END are the source and target events of the edge.
  ;; the simple temporal constraint.

  ((start
    :initarg :start
    :accessor d-edge-start
    :initform nil
    :documentation
    "START stores the events that end the simple temporal constraint.")

   (end
    :initarg :end
    :accessor d-edge-end
    :initform nil
    :documentation
    "END stores the events that end the simple temporal constraint.")

   (ub
    :initarg :ub
    :accessor d-edge-ub
    :initform nil
    :documentation
    "UB stores the upper bound of the distance edge.")

   (initial-ub
    :initarg :ub
    :accessor d-edge-initial-ub
    :initform nil
    :documentation
    "initial-UB stores the original upper bound of the distance edge.
     This can be used to recover the initial value of the edge when UB is changed.")


   (constraint
    :initarg :constraint
    :accessor d-edge-constraint
    :initform nil
    :documentation
    "The CONSTRAINT that distance graph edge is generated from.")

   (lower-bound?
    :initform t
    :initarg :lower-bound?
    :accessor d-edge-lower-bound?
    :documentation "Whether this d-edge is a lower or upper bound."))

  (:documentation

   "This object holds information about a distance graph edge.
    A distance graph edge specifies that:
       (end - start) < ub."))

(defgeneric d-edge-removed? (d-edge)
  (:documentation "True iff DISTANCE EDGE is currently removed from its simple temporal
    network."))

(defmethod d-edge-removed? ((d-edge d-edge))
  "True iff DISTANCE EDGE is currently removed from its simple temporal network.
    Basic D-EDGES are never removed."
  nil)


(defmethod initialize-instance :after
    ((d-edge d-edge) &key (calculate-arc-type t) &allow-other-keys)

  "Creates a new distance-edge of a simple temporal network"

  (with-slots (start end ub initial-ub constraint lower-bound?) d-edge

    (let ((STN (event-network start)))

      (debug-print-for :itc t "New edge ~a," d-edge)

      ;; Associates edge with its constraint.
      (stn-add-d-edge! d-edge STN)

      (unless (null constraint)

        (push d-edge (stc-d-edges constraint)))

      ;; Associates edge with its events.
      (debug-print-for :itc t
                       "  made successor of ~a and predecessor of ~a."
                       start end)

      (push d-edge (event-successors start))
      (push d-edge (event-predecessors end))

      ;; Replace the infinity numbers in the distance graph with a real number
      ;; to avoid ITC failures.
      (when (b= +infinity+ ub)
        (setf ub 1000000))
      (when (b= +-infinity+ ub)
        (setf ub -1000000))
      ;; Make a copy of the ub
      (setf initial-ub ub)

      ;;Decide whether this is a lower bound.
      (when calculate-arc-type

        ;;grab the opposing edge.
        (let ((opposite-d-edge (find-opposing-d-edge d-edge) ))

          (cond
            ((b> 0 ub)

             (when (and (not (null opposite-d-edge))
                        (not (b> 0 (d-edge-ub opposite-d-edge))))

               ;; When the opposing edge exists and has a zero weight,
               ;; then it must be an upper bound because this is definitely a lb.
               (setf (d-edge-lower-bound? opposite-d-edge) nil)))

            ((eql 0 ub)

             (unless (null opposite-d-edge)

               ;; If the opposite edge exists
               ;; this one is whatever that one is not.
               (setf lower-bound? (not (d-edge-lower-bound? opposite-d-edge)))))

            ((b> ub 0)

             (if (not (null opposite-d-edge))

                 ;; if this one is positive,
                 ;; if the opposite exists,
                 ;; it must oppose that one because both can be positive
                 (setf lower-bound? (not (d-edge-lower-bound? opposite-d-edge)))

                 ;; otherwise, this is an ub (which is usually true).
                 (setf lower-bound? nil))))))))

  'T)


;;;            ***   Printing a distance edge   ***

(defmethod print-object ((obj d-edge) stream)

  (with-slots (ub start end lower-bound?) obj
    (format stream "~a->~a[~a]" start end ub)
    (when lower-bound?
      (format stream "(lb)"))))


;;; Accessors

(defgeneric find-opposing-d-edge (d-edge)
  (:documentation
   "Given D-EDGE from A to B,
    Returns a d-edge from B to A."))

(defmethod find-opposing-d-edge ((d-edge d-edge))
  "Given D-EDGE from A to B,
    Returns a d-edge from B to A."

  (with-slots (start end) d-edge
    (first (event-pair-increasing-d-edges
            (get-event-pair end start (event-network (d-edge-start d-edge)))))))

(defgeneric d-edge-upper-bound? (d-edge)
  (:documentation
   "A simple accessor function to avoid inversion in other places."))

(defmethod d-edge-upper-bound? ((d-edge d-edge))

  "A simple accessor function to avoid inversion in other places."

  (not (d-edge-lower-bound? d-edge)))

(defgeneric find-event-pair-max-value-matching-d-edge (event-pair d-edge)
  (:documentation
   "For a d-edge, the first one in the event pair is fine."))

(defmethod find-event-pair-max-value-matching-d-edge ((event-pair event-pair) (d-edge d-edge))
  "For a d-edge, the first one in the event pair is fine."
  (d-edge-ub (first (event-pair-increasing-d-edges event-pair))))
