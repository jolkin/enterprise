;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;; ***********************************************************************
;;;
;;;                CS Essential Variable Objects
;;;
;;; ***********************************************************************

;;; FIX:
;;; o Change accessor to reader for state-space and source?
(defclass cs-essential-variable ()

  ((name
    :initarg :name
    :initform nil
    :accessor cs-variable-name ;; Accessor allows assignment by subclass initialization.

    :documentation "NAME is any lisp object or expression
                    that names variable.  A constraint system
                    may have at most one variable with a given NAME.")

   (state-space
    :initarg :state-space
    :accessor cs-variable-state-space

    :documentation "The constraiont-system that
                    CS-VARIABLE is associated with.")
   (source
    :initarg :source
    :accessor cs-variable-source
    :initform nil
    :documentation "The object that created cs-variable."))

  (:documentation "CS variable object, holding information
                   associated with a variable."))


;;; Note: When we unify state-space between cangen and constraint-system,
;;;       state-variable-/state-space-constraint-system needs to generalize,
;;;       for example, to -solver.

(defgeneric cs-variable-constraint-system (variable)
  (:documentation
   "=> Constraint system.
    Constraint-system that operates over state-space of VARIABLE."))

(defmethod cs-variable-constraint-system
    ((variable cs-essential-variable))
  "=> constraint-system
   Returns constraint-system that operates over STATE-SPACE."
  (cs-ss-source (cs-variable-state-space variable)))


;;;   ***
;;;   *** Creating Instances of Essential Variables
;;;   ***


(defmethod initialize-instance :after
    ((variable cs-essential-variable)
     &key &allow-other-keys)

  "=> Called for effect.
   Creates a new cs variable object,
   associated with STATE-SPACE.
   + NAME is any lisp object, denoting a variable,
   + SOURCE is the object that created variable, and
   + STATE-SPACE is a cs-state-space object
      that variable is part of."

  (setup-variable-name! variable)

  (with-slots (name state-space source) variable

    ;; Check for pre-existing variable and if so, warn.
    (let ((pre-existing-variable
           (find-cs-ss-variable state-space name)))

      (unless (null pre-existing-variable)
        (warn "Variable ~A already defined for STATE-SPACE ~A ~
               by source ~A.  Replacing with new variable, defined by source ~A."
              name state-space
              (cs-variable-source pre-existing-variable)
              source)))

    ;; Record new.
    (debug-print-for
     :CS t "New cs variable ~A." name)

    (setf (find-cs-ss-variable state-space name)
          variable))

  T)


(defgeneric setup-variable-name! (cs-essential-variable)
  (:documentation
   "=> Called for effect.
    Constructs name of variable, when derived from other attributes
    of the variable instance, rather than being supplied directly."))

(defmethod setup-variable-name! ((variable cs-essential-variable))
  "=> Called for effect.
   Constructs name of proposition, when derived from other attributes
   of the proposition instance.

   By default the name is passed in explicitly."

  (with-slots (name) variable
    (unless name
      (error "No name specified for new variable ~s." variable))))


;;;   ***
;;;   *** Printing CS Variables
;;;   ***

(defmethod print-object ((obj cs-essential-variable) stream)

  "=> Called for effect.
     Prints name of OBJ to STREAM.
     + OBJ is a cs-variable object.
     + STREAM denotes a Lisp stream."

  (with-slots (name) obj
    (format stream "~a" name)))
