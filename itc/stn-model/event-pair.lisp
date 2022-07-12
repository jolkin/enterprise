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
;;;                EVENT PAIR Objects
;;;
;;; ***********************************************************************

;;; Used by an STN to index all temporal constraints / distance edges
;;; between pairs of events in the STN.

(defclass event-pair ()

  ;; List of all distance edges from start to end of the event pair.

  ((start
    :initarg :start
    :accessor event-pair-start
    :initform nil
    :documentation "START event of all D-EDGES.")

   (end
    :initarg :end
    :accessor event-pair-end
    :initform nil
    :documentation "END event of all D-EDGES.")

   (increasing-d-edges
    :initform '()
    :accessor event-pair-increasing-d-edges
    :documentation "List of edges from START to END, sorted in increasing
                     order of upper bound.")

   (decreasing-d-edges
    :initform '()
    :accessor event-pair-decreasing-d-edges
    :documentation "List of edges from START to END, sorted in decreasing
                    order of upper bound."))

  (:documentation "Record of all edges from START to END of a network.
                   Used to propagate effects when one or more edges between
                   START and END are inserted and/or removed."))


;;; *** Creation and retrieval of event pairs.

(defmacro find-event-pair (x y STN)

  " Looks up and returns the event-pair object associated
    with events X and Y for simple temporal network STN.
    If the objectdoes not exist, this function returns NIL."

  `(gethash (list ,x ,y)
            (STN-event-pair-ht ,STN)))

(defgeneric get-event-pair (x y STN)
  (:documentation
   "Returns a unique event pair object for simple temporal network STN
    for events X to Y.  If the object already exists, this function is
    returned; otherwise,  a new object is created, associated with STN
    and returned.

    Note: This is the preferred way to create a new event-pair object,
    since it avoids duplication."))

(defmethod get-event-pair (x y (STN STN))

  " Returns a unique event pair object for simple temporal network STN
    for events X to Y.  If the object already exists, this function is
    returned; otherwise,  a new object is created, associated with STN
    and returned.

    Note: This is the preferred way to create a new event-pair object,
    since it avoids duplication."

  (or (find-event-pair x y STN)
      (make-instance 'event-pair
                     :start x
                     :end y
                     :network STN)))


(defmethod initialize-instance :after
    ((event-pair event-pair)
     &key network)

  "Creates and returns a new event pair object for simple temporal
   network STN."

  (with-slots (start end) event-pair
    (setf (find-event-pair start end network) event-pair))
  'T)


(defmethod print-object ((obj event-pair) stream)

  " Print an EVENT-PAIR name."

  (with-slots (start end) obj
    (format stream "(~a, ~a)"  start end)))


;;;   ***
;;;   ***   Edges of Event-Pairs
;;;   ***

(defgeneric event-pair-lowest-bound-inserted-d-edge (event-pair)
  (:documentation
   "Returns the inserted edge of EVENT-PAIR
    that has the least upper bound value.
    Returns nil if no such d-edge is inserted."))

(defmethod event-pair-lowest-bound-inserted-d-edge ((event-pair event-pair))

  "Returns the inserted edge of EVENT-PAIR
   that has the least upper bound value.
   Returns nil if no such d-edge is inserted."

  ;; The following exploits the fact that an event-pairs
  ;; distance edges are listed in increasing value of upperbound.
  (loop for d-edge in (event-pair-increasing-d-edges event-pair)
     do (return d-edge)
     finally (return nil)))

(defgeneric event-pair-highest-bound-inserted-d-edge
    (event-pair)
  (:documentation
   "Returns the inserted edge of EVENT-PAIR
    that has the least upper bound value.
    Returns nil if no such d-edge is inserted."))

(defmethod event-pair-highest-bound-inserted-d-edge
    ((event-pair event-pair))

  "Returns the inserted edge of EVENT-PAIR
   that has the least upper bound value.
   Returns nil if no such d-edge is inserted."

  ;; The following exploits the fact that an event-pairs
  ;; distance edges are listed in decreasing value of upperbound.
  (loop for d-edge in (event-pair-decreasing-d-edges event-pair)
      do (return d-edge)
      finally (return nil)))
