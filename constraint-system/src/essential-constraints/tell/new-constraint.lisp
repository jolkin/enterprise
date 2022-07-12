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
;;;          Interface Function: New Constraint
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric new-constraint (constraint-system &rest constraint-description
                            &key source type check? &allow-other-keys)
  (:documentation
   "=> constraint object.
    Creates a new constraint for CONSTRAINT-SYSTEM, which is described by
    CONSTRAINT-DESCRIPTION, and whose source is SOURCE. The returned object
    is an instance of the class associated with TYPE for CONSTRAINT-SYSTEM.

    + CONSTRAINT-SYSTEM is an essential-constraint-system object.
      + Its DEFAULT-CONSTRAINT-TYPE-NAME slot specifies a default constraint
        type, when none is specified to new-constraint.
      + It implements CONSTRAINT-TYPE-CLASS methods that map CONSTRAINT-TYPE
        names to classes that implement them.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CONSTRAINT-DESCRIPTION is a keyword / value property list,the specifies
       parameters of the constraint to be instantiated.

    + TYPE is the name of a constraint type, defined for CONSTRAINT-SYSTEM.
      These names are specified when CONSTRAINT-SYSTEM's class is defined,
      and is typically a keyword (e.g., :clause or :all-diff).  Name :DEFAULT
      indicates what ever is specified as the default constraint type.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect.

     The function creates a new constraint, but DOES NOT insert it into
     CONSTRAINT-SYSTEM, i.e., the constraint is a removed constraint.

     Constraint may be inserted later by calling INSERT-CONSTRAINT.

     This function DOES NOT check for duplicate constraints,but merely
     proceeds to create additional copies.

     The function returns the newly created constraint."))

;;; Fix:
;;; o Ask Peng if he wants can-be-relaxed? to be included in all
;;;   subclasses of constraints.
;;;   If so, it needs to be part of constraint instantiation for
;;;   relaxable constraints or essential-constraint.

;;; To Do:
;;; o Modify new-constraint so that it produces a unique
;;;   constraint for each constraint-description, using a hash.
(defmethod new-constraint :around
    ((constraint-system essential-constraint-system)
     &key &allow-other-keys)

  "=> essential-constraint instance.
   Return a new constraint for CONSTRAINT-SYSTEM according to
   CONSTRAINT-DESCRIPTION, whose source is SOURCE.
   The returned object is an instance of the class associated
   with TYPE for CONSTRAINT-SYSTEM.
   See defgeneric for details.

   This :around method prints trace messages."

  (let ((constraint (call-next-method)))

    (debug-print-for :cs t "Created constraint ~A for ~A."
                     constraint constraint-system)

    ;; Return the new constraint.
    constraint))


(defmethod new-constraint ((constraint-system essential-constraint-system)
                           &rest constraint-description
                           &key (source nil) (type :default) &allow-other-keys)

  "=> essential-constraint instance.
   Return a new constraint for CONSTRAINT-SYSTEM according to
   CONSTRAINT-DESCRIPTION, whose source is SOURCE.
   The returned object is an instance of the class associated
   with TYPE for CONSTRAINT-SYSTEM.
   See defgeneric for details. "

  (debug-print-for :cs t "Creating constraint of type ~a for ~a."
                   type constraint-system)

  (let ((constraint-class (constraint-type-class constraint-system type)))

    (when (eql constraint-class :UNRECOGNIZED-TYPE)
      (error "~a is not a defined constraint-type for ~a."
             type constraint-system))

    (check-valid-constraint-class! constraint-system type constraint-class
                                   :instantiating-new-constraint)

    (apply 'make-instance
           constraint-class
           :constraint-system constraint-system
           :source source
           (remove-from-plist constraint-description :source))))
