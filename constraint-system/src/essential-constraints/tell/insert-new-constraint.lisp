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
;;;          Interface Function: Insert-New-Constraint
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric insert-new-constraint  (constraint-system
                                    &key source name type &allow-other-keys)

  (:documentation
   "=> constraint object.
       Creates a new constraint for CONSTRAINT-SYSTEM,
       which is described by CONSTRAINT-DESCRIPTION,
       and whose source is SOURCE.

       The returned object is an instance of the constraint class
       corresponding to type.

       See defgeneric for new-constraint and insert-constraint
       for details."))

(defmethod insert-new-constraint
    ((constraint-system essential-constraint-system)
     &rest constraint-description
     &key &allow-other-keys)

  "=> constraint object.
    Creates a new constraint object corresponding to CLAUSE,
    and inserts it into CONSTRAINT-SYSTEM.
    + CONSTRAINT-SYSTEM is an essential constraint system object.

    See the documentation string associated with defgeneric."

  ;; create the constraint

  (let ((constraint (apply #'new-constraint constraint-system constraint-description)))

    ;; add it to the constraint-system.
    (insert-constraint constraint-system constraint)

    ;; and return it
    (values constraint)))
