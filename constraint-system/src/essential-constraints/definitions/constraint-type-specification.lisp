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

;; FIX:
;;; o Change name of slot CONSTRAINT-TYPE to DEFAULT-CONSTRAINT-TYPE-NAME.
;;;   - Update classes in ITC, simple-ILP/conditional, and Peng's GC.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Specifying and Accessing the Constraint Types
;;;                     for a Constraint System
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Method CONSTRAINT-TYPE-CLASS specifies the mapping of CONSTRAINT-TYPE-NAMES,
;;; specified in user constraint descriptions, to classes that implement them.

;;; New types can be added through defmethods with EQL types.  For example,
;;; a mapping from :simple-temporal to 'ITC-STC can be specified by:

;; (defmethod constraint-type-class ((constraint-system essential-constraint-system)
;;                                   (constraint-type-name (eql :simple-temporal)))

;;   "Constraint class for the constraint type named :SIMPLE-TEMPORAL.
;;    See generic function's documentation string. "

;;   'ITC-STC)

(defgeneric constraint-type-class (constraint-system constraint-type-name)
  (:documentation
   "=> subclass of essential-constraint or
       (values subclass component-constraint-system) for mixed constraint systems.
    Returns the class type that implements constraints specified by :type CONSTRAINT-TYPE-NAME,
    or :UNRECOGNIZED-TYPE, if none specified.
   + CONSTRAINT-SYSTEM is a valid constraint-system object.
   + CONSTRAINT-TYPE-NAME is the name of a valid constraint type
     that CONSTRAINT-SYSTEM implements.
   The mapping of names to classes is specified by implementing
   constraint-type-class methods with EQL type specifiers;
   for example, ( ... (constraint-type-name (eql :simple-temporal)))."))


(defmethod constraint-type-class ((constraint-system essential-constraint-system)
                                  (constraint-type-name T))

  "=>
   See generic function's documentation string.
   Handles the case when constraint-type-name is not a defined constraint type.
   Returns :unrecognized-type."
  :unrecognized-type)

(defmethod constraint-type-class ((constraint-system essential-constraint-system)
                                  (constraint-type-name (eql :DEFAULT)))

  "Handles the case when the default constraint-type is requested.
   This is the type specified in the constraint-type slot of constraint-system.

   See generic function's documentation string."

  (with-slots (default-constraint-type-name) constraint-system

    (cond ((and (find-class default-constraint-type-name nil)
                (subtypep default-constraint-type-name 'essential-constraint))

           ;; For legacy, default-constraint-type-name can be
           ;; a class implementing the default constraint, rather than
           ;; the constraint type name.
           default-constraint-type-name)

          (:otherwise

           ;; Normally, the default is a defined constraint-type-name.
           (constraint-type-class constraint-system default-constraint-type-name)))))


;;; *** Checking that a default constraint-class is specified.

(defgeneric check-valid-constraint-class! (constraint-system constraint-type-name constraint-class reason)

  (:documentation
   "=> T or nil.
   Returns T iff CONSTRAINT-CLASS, specified for CONSTRAINT-TYPE-NAME of CONSTRAINT-SYSTEM,
   is a subclass ESSENTIAL-CONSTRAINT-SYSTEM.
   + CONSTRAINT-SYSTEM is an instance of ESSENTIAL-CONSTRAINT-SYSTEM,
   + CONSTRAINT-TYPE-NAME is the name of a defined constraint type of CONSTRAINT-SYSTEM.
     with associated CONSTRAINT-CLASS."))

(defmethod check-valid-constraint-class! ((constraint-system essential-constraint-system)
                                          constraint-type-name
                                          constraint-class
                                          reason)

  "See documentation string of defgeneric. "

  (unless (subtypep constraint-class 'ESSENTIAL-CONSTRAINT)
    (Error "When ~a, constraint class ~a, specified to handle constraint-type ~a of ~a, ~
              is not a subclass of ESSENTIAL-CONSTRAINT. ~
              See slot CONSTRAINT-TYPE."
           reason constraint-class constraint-type-name constraint-system)
    nil)
  T)
