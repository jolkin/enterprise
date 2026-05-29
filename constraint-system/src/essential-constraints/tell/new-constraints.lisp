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

;;; Check:
;;; o Does this duplicate in any way establish-constraints! ?

(defgeneric new-constraints
    (constraint-system constraint-descriptions
     &key source check? &allow-other-keys)
  (:documentation
   "=> (LIST CONSTRAINT-OBJECT)
    Given a list of CONSTRAINT-DESCRIPTIONS,
    creates corresponding constraint objects
    for CONSTRAINT-SYSTEM with SOURCE being the reason for creation.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect.

    RETURNS a corresponding list of constraint object for
    constraint-system, in the same order as
    CONSTRAINT-DESCRIPTIONS.

    Does not assert the constraints into CONSTRAINT-SYSTEM,
    this is performed through a separate function."))

(defmethod new-constraints
    ((constraint-system essential-constraint-system)
     constraint-descriptions
     &key (source :none) (check? nil) &allow-other-keys)

  "=> (LIST CONSTRAINT-OBJECT)
   Given a list of CONSTRAINT-DESCRIPTIONS,
   creates and returns corresponding constraint objects
   for CONSTRAINT-SYSTEM with SOURCE being the reason for creation.
   See defgeneric for details."

  (unless (null constraint-descriptions)
    (loop for constraint-description in constraint-descriptions
       collecting
         (apply #'new-constraint
                `(,constraint-system :source ,source :check? ,check? . ,constraint-description)))))
