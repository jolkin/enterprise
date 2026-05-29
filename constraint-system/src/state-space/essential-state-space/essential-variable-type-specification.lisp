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
;;;   Declaring Variable-Type Names and Associated Classes for a State Space
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Method VARIABLE-TYPE-CLASS specifies the mapping of VARIABLE-TYPEs,
;;; as specified in user variable descriptions (new-variable ...),
;;; to classes that implement them.

;;; New variable types can be added through defmethods with EQL types.
;;; For example, a mapping from :finite-domain to +cs-finite-domain-variable-class+ can be
;;; specified by:

;;;    (defmethod variable-type-class ((state-space state-space)
;;;                                    (variable-type-name (eql :finite-domain)))

;;;      "Variable class for the variable type named :FINITE-DOMAIN.
;;;       See generic function's documentation string. "

;;;      +cs-finite-domain-variable-class+)

(defgeneric variable-type-class (state-space variable-type-name)
  (:documentation
   "=> subclass of +cs-essential-variable-class+ or
       (values subclass component-state-space), in the case of mixed state spaces.
    Returns the class type that implements variables specified by VARIABLE-TYPE-NAME.
    Returns :UNRECOGNIZED-TYPE, if none specified.
   + STATE-SPACE is a valid essential-state-space object.
   + VARIABLE-TYPE-NAME is the name of a valid variable type
     that STATE-SPACE implements.
   The mapping of names to classes is specified by implementing
   variable-type-class methods with EQL type specifiers;
   for example, ( ... (variable-type-name (eql :finite-domain)))."))


(defmethod variable-type-class ((state-space cs-essential-state-space)
                                (variable-type-name T))

  "=> :UNRECOGNIZED-TYPE.
   Handles the case when variable-type-name is not a defined variable type.
   See generic function's documentation string."

  :UNRECOGNIZED-TYPE)


(defmethod variable-type-class ((state-space cs-essential-state-space)
                                (variable-type-name (eql :DEFAULT)))

  "Handles the case when the default variable-type is requested.
   This is the type specified in the DEFAULT-VARIABLE-TYPE-NAME
   slot of state-space.
   See generic function's documentation string."

  (with-slots (default-variable-type-name) state-space
    ;; Return the class associated with the default type name.
    ;; The default type name is normally a defined keyword,
    ;; such as :finite-domain.
    (variable-type-class state-space default-variable-type-name)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Checking That Class of Variable-Type-Name is Legal
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric check-valid-variable-class! (state-space variable-type-name variable-class reason)

  (:documentation
   "=> T or nil.
   Returns T iff VARIABLE-CLASS, specified for VARIABLE-TYPE-NAME of STATE-SPACE,
   is a subclass of +CS-ESSENTIAL-VARIABLE-CLASS+
   + STATE-SPACE is an instance of ESSENTIAL-STATE-SPACE,
   + VARIABLE-TYPE is the name of a defined variable type of STATE-SPACE,
     with associated VARIABLE-CLASS."))

(defmethod check-valid-variable-class! ((state-space cs-essential-state-space)
                                        variable-type-name
                                        variable-class
                                        reason)

  "=> T or nil.
   Returns T iff VARIABLE-CLASS, specified for VARIABLE-TYPE of STATE-SPACE,
   is a subclass +essential-variable-class+.
   See documentation string of defgeneric. "

  (unless (subtypep variable-class +cs-essential-variable-class+)
    (Error "When ~a, variable class ~a, specified to handle variable-type ~a of ~a, ~
            is not a subclass of +cs-essential-variable-class+."
           reason variable-class variable-type-name state-space)
    nil)
  T)
