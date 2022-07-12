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

;;; Fix:
;;; o Theses functions end with !, but the other new and insert fns don't.  Is this consistent?
(defgeneric insert-new-base-constraints! (constraint-system
                                          base-constraint-descriptions
                                          &key source check? &allow-other-keys)
  (:documentation
   "=> Called for effect.
    Insert the BASE CONSTRAINTS into CONSTRAINT SYSTEM.

    + CONSTRAINT-SYSTEM is a constraint-system object.

    + Each BASE-CONSTRAINT-DESCRIPTION is a keyword / value property list,
      which specifies parameters of the constraint to be instantiated.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect."))

(defmethod insert-new-base-constraints! ((constraint-system essential-constraint-system)
                                         base-constraint-descriptions
                                         &key (source :none) (check? nil) &allow-other-keys)

  "=> Called for effect.
   Insert the BASE CONSTRAINTS in CONSTRAINT SYSTEM.
   See defgeneric."

  ;;   Create and associate the base constraints.
  (let ((base-constraints
         (new-constraints constraint-system base-constraint-descriptions
                          :source  source :check? check?)))
    (setf (constraint-system-base-constraints constraint-system)
          base-constraints)


    ;;(print (constraint-system-base-constraints constraint-system))
    ;;   Insert the base constraints.
    (loop for base-constraint
       in (constraint-system-base-constraints constraint-system)
       do (insert-constraint constraint-system base-constraint))
    T))

(defgeneric new-sat-constraints! (constraint-system
                                  sat-constraint-descriptions-list
                                  &key source check? &allow-other-keys)
  (:documentation
   "=> Called for effect.
    Create and associate the SAT constraints with CONSTRAINT-SYSTEM.
    This is a list of collections of constraints, where each collection
    must be satisfied (the union of the collections could be violated).
    Constraints are NOT inserted.

    + CONSTRAINT-SYSTEM is a constraint-system object.

    + Each SAT-CONSTRAINT-DESCRIPTION is a keyword / value property list,
      which specifies parameters of the constraint to be instantiated.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect."))

(defmethod new-sat-constraints! ((constraint-system essential-constraint-system)
                                 sat-constraint-descriptions-list
                                 &key (source :none) (check? nil) &allow-other-keys)

  "=> Called for effect.
   Create and associate the SAT constraints with CONSTRAINT-SYSTEM.
   Not inserted.  See defgeneric."

  (let ((sat-constraints-list
         (if (or (null sat-constraint-descriptions-list)
                 (eql sat-constraint-descriptions-list
                      :no-sat-constraints))

             ;; :no-sat-constraints is equivalent to '().
             '()

             (loop for constraint-descriptions
                in sat-constraint-descriptions-list
                collecting (new-constraints constraint-system constraint-descriptions
                                            :source  source :check? check?)))))
    (setf (constraint-system-sat-constraints-list constraint-system)
          sat-constraints-list)

    T))

(defgeneric new-unsat-constraints!
    (constraint-system
     unsat-constraint-descriptions-list
     &key source check? &allow-other-keys)
  (:documentation
   "=> Called for effect.
    Create and associate the UNSAT constraints with CONSTRAINT-SYSTEM.
    This is a list of collections of constraints, where each collection
    must be violated.
   Constraints are NOT inserted.

    + CONSTRAINT-SYSTEM is a constraint-system object.

    + Each SAT-CONSTRAINT-DESCRIPTION is a keyword / value property list,
      which specifies parameters of the constraint to be instantiated.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect."))

(defmethod new-unsat-constraints!
    ((constraint-system essential-constraint-system)
     unsat-constraint-descriptions-list
     &key (source :none) (check? nil) &allow-other-keys)

  "=> Called for effect.
   Create and associate the UNSAT constraints with CONSTRAINT-SYSTEM.
   Not inserted.  See defgeneric."

  (let ((unsat-constraints-list

         (if (or (null unsat-constraint-descriptions-list)
                 (eql unsat-constraint-descriptions-list :no-unsat-constraints))

             ;; :no-unsat-constraints is equivalent to '().
             '()

             (loop for unconstraint-descriptions
                in unsat-constraint-descriptions-list
                collecting (new-constraints constraint-system unconstraint-descriptions
                                            :source source :check? check?)))))

    (setf (constraint-system-unsat-constraints-list constraint-system)
          unsat-constraints-list)

    T))
