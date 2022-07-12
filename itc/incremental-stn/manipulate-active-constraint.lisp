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


;;;   *** Inserting and Removing Active Constraints

(defmethod insert-active-constraint!
    ((constraint-system ITC-STN) (constraint itc-stc))
  "=> Called for effect.
   Inserts CONSTRAINT into CONSTRAINT-SYSTEM, given that
   CONSTRAINT's guard is satisfied, and constraint is currently removed.
   Assumes that constraint is a CONDITIONAL-CONSTRAINT object.

   See comments associated with insert-constraint!"
    (dolist (edge (stc-d-edges constraint))
      (insert-d-edge! edge)

      ;; Restore the initial ub when inserting the constraints
      (setf (d-edge-ub edge) (d-edge-initial-ub edge))))

;;; Fix:
;;; o BCW - Why do we change edges to near infinity, rather than
;;;         removing the edge?  Is this about edge connectivity?
;;;         Sending to near infinity doesn't perform well.  We need
;;;         a better solution.
(defmethod remove-active-constraint!
    ((constraint-system ITC-STN) (constraint itc-stc))

  "=> Called for effect.
   Removes CONSTRAINT from CONSTRAINT-SYSTEM, given that
   CONSTRAINT's guard is up to now satisfied, and constraint is currently inserted.
   Assumes that constraint is a CONDITIONAL-CONSTRAINT object.

   See comments associated with insert-constraint!"

  (dolist (edge (stc-d-edges constraint))
    ;;(remove-d-edge! edge)

    ;; Instead of removing the edge. Change it to infinity!
    (setf (d-edge-ub edge) 1000000)
    (queue-changed-d-edge! edge)))
