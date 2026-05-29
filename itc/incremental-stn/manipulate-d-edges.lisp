;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-2010 Brian C. Williams, MIT.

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

(defmethod insert-d-edge! ((edge itc-d-edge))

  "Inserts removed distance EDGE into its constraint-system.
   This function updates the queues of edge's constraint-system.
   Propagation is not initiated by this function.
   When queried, these queues are used to determine event bounds
   and consistency.
   Note: edge does not need to be queued unless consistency has
   been previously checked.

   If EDGE is already inserted, this function does nothing.

   The function is called for effect, it does not return anything
   meaningful."

  (debug-print-for :itc t "    Inserting d-edge ~A." edge)

  (cond ((not (d-edge-removed? edge))
         ;; Edge is already in constraint-system,
         ;; nothing needs to be done.
         (debug-print-for :itc t "      ~a already inserted, do nothing."
                          edge)
         nil)

        (:otherwise

         ;; Insert d-edge.
         (setf (d-edge-removed? edge) nil)

         ;; Queue edge in order to propagate changes, upon query.
         (queue-changed-d-edge! edge)
         T)))


;;;   ***
;;;   *** Removing Distance Edges ***
;;;   ***

(defmethod remove-d-edge! ((edge itc-d-edge))

  "Removes distance EDGE from its constraint-system.  Sets up the queues
   to find alternative support for removed consequences and for
   propagating changes.
   Propagate! IS NOT called by this function, but on demand.
   Note: edge is not queued unless consistency has been
   previously checked.

   If EDGE is already removed, this function does nothing.

   The function is called for effect, it does not return
   anything meaningful."

  (debug-print-for :itc t "    Removing d-edge ~A." edge)
  (cond ((d-edge-removed? edge)

         ;; Edge is already removed from constraint-system,
         ;; nothing needs to be done.
         (debug-print-for :itc t "      ~a already removed, do nothing."
                          edge)
         nil)

        (:otherwise

         ;; Set the removed status of EDGE.
         (setf (d-edge-removed? edge) t)

         ;; Queue edge to propagate change, upon query.
         (queue-changed-d-edge! edge)
         T)))
