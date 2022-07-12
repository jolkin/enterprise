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
;;;                ITC EVENT PAIR Objects
;;;
;;; ***********************************************************************

(defclass itc-event-pair (event-pair)

  ;; List of all distance edges from start to end of the event pair.

  ((queued?
    :initform nil
    :accessor event-pair-queued?
    :documentation "True iff one or more d-edges has been inserted/removed
                    and the change needs to be propagated."))

  (:documentation "Record of all edges from START to END of a network.
                   Used to propagate effects when one or more edges between
                   START and END are inserted and/or removed."))

;;; *** Queue management for changed event pairs.

;;; An event pair (X, Y) is changed if an edge from
;;; X to Y has been inserted or removed.

(defmacro event-pair-queued! (event-pair)

  "Returns true IFF event-pair is queued for
   incremental update.  An event-pair is queued
   iff one or more of its d-edges has been
   inserted and/or removed."

  `(setf (event-pair-queued? ,event-pair) T))

(defmacro event-pair-dequeued! (event-pair)

  "Returns true IFF event-pair is NOT queued for
   incremental update."

  `(setf (event-pair-queued? ,event-pair) nil))

(defmacro has-event-pairs-queued? (STN)

  "Returns true IFF simple temporal network STN
   has one or more event-pairs queued for
   incremental update."

  `(not (queue-empty?
         (stn-event-pair-queue ,STN))))

(defgeneric has-queued-constraints? (network)
  (:documentation
   "Returns True iff network has one or more constraints
    queued for propagation."))

(defmethod has-queued-constraints? ((network ITC-STN))

  "Returns True iff network has one or more constraints
   queued for propagation."

  (has-event-pairs-queued? network))

(defgeneric queue-changed-event-pair! (event-pair STN)
  (:documentation
   "Queues EVENT-PAIR if it hasn't already been queued
    for incremental update of simple temporal network STN.
    An event-pair is queued when one or more of its distance
    edges has been inserted and/or removed."))

(defmethod queue-changed-event-pair!
    ((event-pair event-pair) (STN ITC-STN))

  "Queues EVENT-PAIR if it hasn't already been queued
   for incremental update of simple temporal network STN.
   An event-pair is queued when one or more of its distance
   edges has been inserted and/or removed."

  (unless (event-pair-queued? event-pair)

    (event-pair-queued! event-pair)
    (queue-insert! event-pair (stn-event-pair-queue STN))))

(defgeneric dequeue-changed-event-pair (STN)
  (:documentation
   "Returns an event-pair of simple temporal network STN
    such that one of more of the distance edges Of
    event pair has been inserted and/or removed."))

(defmethod dequeue-changed-event-pair ((STN ITC-STN))

  "Returns an event-pair of simple temporal network STN
   such that one of more of the distance edges Of
   event pair has been inserted and/or removed."

  (dequeue-changed-event-pair-from-queue
   (stn-event-pair-queue STN)))

(defun dequeue-changed-event-pair-from-queue
    (stn-event-pair-queue)

  "Returns an event-pair of STN-EVENT-PAIR-QUEUE
   such that one of more of the distance edges of
   event pair has been inserted and/or removed."

  (let ((event-pair (queue-pop stn-event-pair-queue)))

    (cond ((null event-pair)

           nil)

          (:otherwise

           (event-pair-dequeued! event-pair)
           event-pair))))


;;; *** Creation and retrieval of event pairs.

(defmethod get-event-pair (x y (STN ITC-STN))

           " Returns a unique event pair object for simple temporal network STN
    for events X to Y.  If the object already exists, this function is
    returned; otherwise,  a new object is created, associated with STN
    and returned.

    Note: This is the preferred way to create a new event-pair object,
    since it avoids duplication."

           (or (find-event-pair x y STN)

               (make-instance 'itc-event-pair
                 :start x
                 :end y
                 :network STN)))


;;; *** Tightest Bounding Ege between Event Pairs.

(defmethod event-pair-lowest-bound-inserted-d-edge ((event-pair itc-event-pair))

  "Returns the inserted edge of EVENT-PAIR
   that has the least upper bound value.
   Returns nil if no such d-edge is inserted."

  ;; The following exploits the fact that an event-pairs
  ;; distance edges are listed in increasing value of upperbound.
  (loop for d-edge in (event-pair-increasing-d-edges event-pair)
      unless (d-edge-removed? d-edge)
      do (return d-edge)
      finally (return nil)))

(defmethod event-pair-highest-bound-inserted-d-edge
    ((event-pair itc-event-pair))

  "Returns the inserted edge of EVENT-PAIR
   that has the least upper bound value.
   Returns nil if no such d-edge is inserted."

  ;; The following exploits the fact that an event-pairs
  ;; distance edges are listed in decreasing value of upperbound.
  (loop for d-edge in (event-pair-decreasing-d-edges event-pair)
      unless (d-edge-removed? d-edge)
      do (return d-edge)
      finally (return nil)))
