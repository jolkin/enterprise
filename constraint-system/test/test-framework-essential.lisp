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
;;;             Support for Stand Alone Testing:
;;;                Dummy Constraint System and Constraint
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass Dummy-Constraint-System (essential-constraint-system)

  ((name
    :initform (gentemp "Dummy-CS-")
    :documentation "NAME is any lisp object or expression
                    that names dummy constraint system.")

   (constraint-conflicts
    :initarg :constraint-conflicts
    :initform '()
    :documentation "Subsets of constraints that are mutually inconsistent."))

  (:documentation "A dummy constraint system, used for testing.
                   Constraints are atomic symbols, and consistency is
                   specified through conflicts over the constraint symbols."))

(defclass Dummy-Constraint (Essential-Constraint)

  ()

  (:documentation "A dummy constraint, used for testing.
                   Constraints are atomic symbols, and consistency is
                   specified through conflicts over constraint symbols."))

(defmethod new-constraint
    ((constraint-system dummy-constraint-system)
     &key name source &allow-other-keys)

  "Creates a new constraint for CONSTRAINT-SYSTEM named NAME,
   which is created by source SOURCE.

   The function creates a new constraint, but DOES NOT insert it into
   CONSTRAINT-SYSTEM, i.e., the constraint is a removed constraint.
   Constraint may be inserted later by calling INSERT-CONSTRAINT.

   This function DOES NOT check for duplicate constraints,
   but merely proceeds to create additional copies.

   The function returns the newly created constraint."

  (make-instance 'Dummy-Constraint
                 :name name
                 :source source
                 :constraint-system constraint-system))

(defgeneric set-conflicts! (constraint-system new-conflicts)
  (:documentation
   "Records NEW-CONFLICTS as the complete set of conflicts for CONSTRAINT-SYSTEM.
   NEW-CONFLICTS is a list of conflicts, where each conflict is a list of
   constraints of constraint system that are unsatisfiable.

   Note:  This is not a standard interface function, but special to
   dummy-constraint-system."))

(defmethod set-conflicts! ((constraint-system Dummy-Constraint-System) new-conflicts)

  "Records NEW-CONFLICTS as the complete set of conflicts for CONSTRAINT-SYSTEM.
   NEW-CONFLICTS is a list of conflicts, where each conflict is a list of
   constraints of constraint system that are unsatisfiable.

   Note:  This is not a standard interface function, but special to
   dummy-constraint-system."

  (with-slots (constraint-conflicts) constraint-system

    (setq constraint-conflicts new-conflicts)))

(defmethod remove-constraint ((constraint-system dummy-constraint-system)
                              (constraint dummy-constraint))

  "Removes CONSTRAINT from its CONSTRAINT-SYSTEM.

   When called, this :around method ensures that the primary, :before
   and :after methods are only invoked if constraint is currently inserted.
   In addition, ensures that constraint has been removed from the
   constraint list, and removed? is set to T.

   If CONSTRAINT is already removed, this primary method is not invoked.

   The function Returns T if constraint is newly removed and nil if it
   is already removed from constraint system
   "

  T)

(defmethod consistent? ((constraint-system dummy-constraint-system)
                        &key
;;;                 (return-conflict? T)
;;;                 (key #'identity)
                          &allow-other-keys)

  "Checks consistency of inserted constraints in CONSTRAINT-SYSTEM.
   Returns (values CONSISTENT? CONFLICT).

   CONSISTENT? is non-NIL iff there exists an
   assignment to the CONSTRAINT-SYSTEM's variables
   that satisfy all inserted constraints.

   CONFLICT is always nil.  Dummy doesn't generate conflicts.

    Side Effect:  None"

  ;; Check consistency.
  (let ((consistent?
         (with-slots (inserted-constraints constraint-conflicts) constraint-system
           (not (superset-of-set-element?
                 inserted-constraints constraint-conflicts)))))

    (values consistent? nil)))
