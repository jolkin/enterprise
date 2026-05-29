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


;;;   ***
;;;   *** Inserting Distance Edges ***
;;;   ***

(defgeneric insert-d-edge! (edge)
  (:documentation
   "Just a place-holder - there's no work to be done for a non-itc d-edge."))

(defmethod insert-d-edge! ((edge d-edge))

  "Just a place-holder - there's no work to be done for a non-itc d-edge."

  (debug-print-for :itc t "  Inserting d-edge ~A." edge)

  T)


;;;   ***
;;;   *** Removing Distance Edges ***
;;;   ***

(defgeneric stn-add-d-edge! (d-edge STN)
  (:documentation
   "Adds D-EDGE to lists of all edges of network STN
    that go from event X to Y.
    Maintains one list in increasing order of cost,
    and another in decreasing order."))

(defmethod stn-add-d-edge! ((d-edge d-edge) (STN stn))

  "Adds D-EDGE to lists of all edges of network STN
   that go from event X to Y.
   Maintains one list in increasing order of cost,
   and another in decreasing order."

  (let* ((x (d-edge-start d-edge))
         (y (d-edge-end d-edge))
         ;(ub (d-edge-ub d-edge))
         (event-pair (get-event-pair x y STN)))

    (with-slots (increasing-d-edges decreasing-d-edges) event-pair
      (setf increasing-d-edges
            (merge 'list increasing-d-edges (list d-edge)
                   #'(lambda (i j) (b> (d-edge-ub j) (d-edge-ub i)))))

      (setf decreasing-d-edges
            (merge 'list decreasing-d-edges (list d-edge)
                   #'(lambda (i j) (b> (d-edge-ub i) (d-edge-ub j))))))

    T))


;;;   ***
;;;   *** Removing Distance Edges ***
;;;   ***

(defgeneric remove-d-edge! (edge)
  (:documentation
   "Removes distance EDGE from its network. Since there is no mechanism
    to just mark it as inactive, remove it from the events and event-pair."))

(defmethod remove-d-edge! ((edge d-edge))

  "Removes distance EDGE from its network. Since there is no mechanism
   to just mark it as inactive, remove it from the events and event-pair."

  (debug-print-for :itc t "  Removing d-edge ~a" ;; from ~A."
                   edge)

  (with-slots (start end) edge
    (let ((event-pair (get-event-pair start end (event-network start))))

      (setf (event-pair-increasing-d-edges event-pair) (remove edge (event-pair-increasing-d-edges event-pair)))
      (setf (event-pair-decreasing-d-edges event-pair) (remove edge (event-pair-decreasing-d-edges event-pair)))
      (setf (event-successors start) (remove edge (event-successors start)))
      (setf (event-predecessors end) (remove edge (event-predecessors end))))))
