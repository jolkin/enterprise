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
;;;          Essential Constraint Class
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Is to-be-inserted? used?
;;;   - Define and document to-be-inserted? as a :reader slot?
(defclass Essential-Constraint ()

  ((name
    :initform (gentemp "C-")
    :initarg :name

    :documentation "NAME is any lisp object or expression
                    that names constraint.")

   (constraint-system
    :initarg :constraint-system
    :initform nil
    :reader constraint-constraint-system
    :documentation "The CONSTRAINT SYSTEM that constraint is part of.")

   (source
    :initarg :source
    :initform nil
    :reader constraint-source
    :documentation
    "SOURCE stores domain specific information about the creation of constraint,
     and can be any lisp object.  Typically used to specify the source or
     type of a constraint.")


   (can-be-relaxed?
    :initarg :can-be-relaxed?
    :initform 'T
    :reader constraint-can-be-relaxed?
    :documentation
    "True iff constraint can be relaxed by the problem solver.")

   (removed?
    ;; Initform indicates that constraint starts as removed from constraint-system.
    :initform T
    :reader constraint-removed?
    :documentation
    "True iff CONSTRAINT is currently removed from its constraint-system.")

   (to-be-inserted?
    ;; Initform indicates that constraint starts as not needing to be inserted.
    :initform nil
    :documentation
    "True iff CONSTRAINT needs to be inserted, and hasn't yet."))

  (:documentation "An essential constraint class for all constraint systems
                   that supports the basic constraint system
                   interface of creating, adding and removing contraints."))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Creating a New Constraint
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

                                        ; FIX base-constraints don't seem to be used.  Delete once tests pass.
(defmethod initialize-instance :after
    ((constraint essential-constraint)
     &rest extra-args
     &key &allow-other-keys)

  "Creates a new constraint and associates with its constraint-system."

  (declare (ignore extra-args))

  ;; Associate constraint with its CONSTRAINT-SYSTEM.
  ;; Do not insert.
  (let ((cs (constraint-constraint-system constraint)))
    (with-slots (constraints) cs
      (push constraint constraints))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Recording Constraint as Inserted or Removed.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric mark-inserted! (constraint-system constraint)
  (:documentation
   "=> Called for effect.
   Marks constraint as inserted into constraint-system."))

(defmethod mark-inserted! ((constraint-system essential-constraint-system)
                           (constraint essential-constraint))

  "See documentation string for generic function."
  (with-slots (removed?) constraint
    (setf removed? nil))
  T)

(defgeneric mark-removed! (constraint-system constraint)
  (:documentation
   "=> Called for effect.
   Marks constraint as removed from constraint-system."))

(defmethod mark-removed! ((constraint-system essential-constraint-system)
                          (constraint essential-constraint))

  "See documentation string for generic function."
  (with-slots (removed?) constraint
    (setf removed? T))
  T)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Printing a Short Form for Constraint
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod print-object ((obj essential-constraint) stream)
  "A constraint's printed form is just its name."
  (with-slots (name) obj
    (format stream "~a" name)))
