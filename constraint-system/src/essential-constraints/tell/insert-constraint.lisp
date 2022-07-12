;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2015 Brian C. Williams, MIT.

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
;;;          Interface Function: Insert-Constraint
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Implementation of Standard Constraint System Interface for Dummy

;;;      INSERT-CONSTRAINT is a method that inserts a constraint
;;;       into CONSTRAINT-SYSTEM.  It takes CONSTRAINT-SYSTEM followed by
;;;       CONSTRAINT-OBJECT as arguments.


;;; Check:
;;;  o Should INSERT-CONSTRAINT and REMOVE-CONSTRAINT take a source as input?

(defgeneric insert-constraint (constraint-system constraint)
  (:documentation "=> T or nil.
                   Inserts a CONSTRAINT into CONSTRAINT-SYSTEM.

                   Only involves primary, :before and :after methods
                   if constraint was not already inserted.

                   In addition, ensures that constraint has been placed
                   on the inserted-constraints list, and removed? is set to nil.

                  CONSTRAINT itself must have been created earlier
                  using NEW-CONSTRAINT.

                  If CONSTRAINT is already inserted, this function does nothing.

                 The function Returns T if constraint is newly added and nil if it
                 is already inserted into constraint system." ))

(defmethod insert-constraint :around
    ((constraint-system essential-constraint-system)
     (constraint essential-constraint))

  "Inserts a CONSTRAINT into CONSTRAINT-SYSTEM.

   When called, this :around method ensures that the primary, :before
   and :after methods are only invoked if constraint was not already inserted.
   In addition, ensures that constraint has been placed on the
   inserted-constraints list, and removed? is set to nil.

   CONSTRAINT itself must have been created earlier using NEW-CONSTRAINT.
   If CONSTRAINT is already inserted, this function does nothing.

   The function Returns T if constraint is newly added and nil if it
   is already inserted into constraint system."

  (debug-print-for :cs t "Attempting to insert ~Ainto ~A."
                   constraint
                   constraint-system)

  (with-slots (removed?) constraint
    (cond ((not removed?)

           ;; Constraint is already in constraint-system,
           ;; nothing needs to be done.
           (debug-print-for :cs t "  Already inserted, do nothing.")
           nil)

          (:otherwise

;;;      (debug-print-for :cs t " Inserting ~a." constraint)

           ;; Add mark as inserted and
           (mark-inserted! constraint-system constraint)

           ;; add to the list of inserted constraints.
           (with-slots (inserted-constraints) constraint-system
             (push constraint inserted-constraints))

           ;; This is where a specialization of essential-constraint-system
           ;; performs additional analysis.

           (call-next-method)

           ;; Return that constraint had been removed and insertion succeeded.
           T))))

(defmethod insert-constraint ((constraint-system essential-constraint-system)
                              (constraint essential-constraint))

  "See documentation string for defgeneric.
   Default method does nothing."

  T)
