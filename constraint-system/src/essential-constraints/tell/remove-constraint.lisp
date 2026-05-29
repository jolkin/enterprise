;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2010 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Interface Function: Remove-Constraint
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;  REMOVE-CONSTRAINT is a method that removes a constraint
;;;      from CONSTRAINT-SYSTEM.  It takes CONSTRAINT-SYSTEM followed by
;;;      CONSTRAINT-OBJECT as arguments.  If constraint is already removed,
;;;      does nothing.

(defgeneric remove-constraint (constraint-system constraint)
  (:documentation "=> T or Nil.
                   Removes CONSTRAINT from its CONSTRAINT-SYSTEM.

                   When called, ensures that the primary, :before
                   and :after methods are only invoked if constraint
                   is currently inserted.
                   In addition, ensures that constraint has been
                   removed from the inserted-constraints list, and
                   removed? is set to T.

                   If CONSTRAINT is already removed, this
                   function does nothing.

                  The function Returns T if constraint is
                  newly removed and nil if it is already removed
                  from constraint system."))

(defmethod remove-constraint :around
    ((constraint-system essential-constraint-system)
     (constraint essential-constraint))

  "See documentation string of defgeneric.
   This method updates the list and indicators of inserted constraints, andperforms tracing. "

  (debug-print-for :CS t "Attempting to remove ~A." ;; from ~A."
                   constraint)

  (with-slots (removed?) constraint
    (cond ((not (null removed?))

           (debug-print-for :CS t "  Already removed."))
          (:otherwise
           ;; Nothing needs to be done if the constraint is already removed.

           ;; Set the removed status of the constraint, and
           (mark-removed! constraint-system constraint)

           ;; Remove from the list of inserted constraints.
           (with-slots (inserted-constraints) constraint-system
             (setq inserted-constraints
                   (delete constraint inserted-constraints)))

           ;; This is where a specialization of essential-constraint-system
           ;; performs additional analysis.

           (call-next-method)

           ;; Return that constraint was inserted and removal succeeded.
           T))))
