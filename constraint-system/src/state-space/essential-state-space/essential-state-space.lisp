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
;;;                Essential State Space Objects
;;;
;;; ***********************************************************************

;;; Fix:
;;; o accessor -> reader for source.
(defclass cs-essential-state-space ()

  ((source
    :initarg :source
    :accessor cs-ss-source
    :documentation "SOURCE is the object that created state space,
                    a CONSTRAINT-SYSTEM.")

   (default-variable-type-name
       :allocation :class
     :documentation "Specifies the name of the default variable type
                    used to instantiate cs variables when none is specified,
                    such as :proposition, :finite-domain, integer or real
                    Essential class has no associated variable types.

                    Each type needs a corresponding class defined, which is
                    a subclass of cs-essential-variable,
                    The pairing of variable type name to type class needs to
                    be specified with a defmethod for variable-type-class.")

   (variable-ht
    :initform (make-hash-table :test #'equal)
    :accessor cs-ss-variable-ht
    :documentation "VARIABLE-HT holds the hash table that maps
                    variable names to variable objects.
                    This is used when new constraints or assignments
                    are created.

                    Equal names map to the same objects.

                    Assignments are treated as propositional variables,
                    and hence included in this hash."))

  (:documentation "Type for all state spaces of a constraint-system.
                   Doesn't commit to any data or methods."))

;;; Note: Above we use slot name source, rather than constraint-system in order
;;; to make it easier in the future to collapse cangen and constraint-system state spaces.
;;; A constraint-system is just one source for creating a state-space.
(defgeneric cs-ss-constraint-system (state-space)
  (:documentation "=> constraint-system
                   Returns constraint-system that operates over STATE-SPACE."))

(defmethod cs-ss-constraint-system ((state-space cs-essential-state-space))
  "=> constraint-system
   Returns constraint-system that operates over STATE-SPACE."
  (cs-ss-source state-space))


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   *** Retrieving CS Variables
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmacro find-cs-ss-variable
    (essential-state-space variable-name)

  "=> cs-variable object.
   Returns object representing VARIABLE-NAME for ESSENTIAL-STATE-SPACE.
   If VARIABLE-NAME is not defined in STATE-SPACE, returns NIL.

   + STATE-SPACE is a cs-state-space object.
   + VARIABLE-NAME is an sexpression, naming a cs variable
     of state-space."
  `(gethash ,variable-name
            (cs-ss-variable-ht ,essential-state-space)))
