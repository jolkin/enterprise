;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-15 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)

;;;   ***
;;;   *** Inserting Simple Temporal Constraints
;;;   ***

(defmethod insert-constraint ((constraint-system STN) (constraint stc))

  "Inserts a simple temporal CONSTRAINT into its constraint-system.
   It queues up incremental propagation, used to determine event bounds
   and consistency when queried.  Propagation is not initiated by this
   function.  Note: no queuing is required unless consistency has been
   previously checked.

   CONSTRAINT itself must have been created earlier using NEW-CONSTRAINT.
   If CONSTRAINT is already inserted, this function does nothing.

   The function is called for effect; it does not return anything
   meaningful."
  (debug-print-for :itc t "Inserting ~A" ;; into ~A."
                   constraint)
  ;; NOTE: before  )
  ;;;                constraint-system


  ;; If active, insert its d-edges.
  (dolist (edge (stc-d-edges constraint))
    (insert-d-edge! edge))
  T)
