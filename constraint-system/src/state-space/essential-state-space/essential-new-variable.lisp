;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Interface Function: New Constraint
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric new-variable (state-space-or-constraint-system &rest variable-description
                          &key type name source &allow-other-keys)
  (:documentation
   "=> variable object.
    Creates a new variable for STATE-SPACE-OR-CONSTRAINT-SYSTEM,
    which is described by VARIABLE-DESCRIPTION, and whose source is SOURCE.

    + STATE-SPACE-OR-CONSTRAINT-SYSTEM is either an essential-state-space
      or essential-constraint-system object.
      + Its VARIABLE-TYPE slot specifies a default subclass of
        essential-cs-variable as the variable object to be instantiated.
      + It implements VARIABLE-TYPE-CLASS methods that map VARIABLE-TYPE
        names to classes that implement them.

    + VARIABLE-DESCRIPTION is a keyword / value property list,
      that specifies parameters of the variable to be instantiated,
      including the following.

    + TYPE is the name of a variable type, defined for STATE-SPACE or CONSTRAINT-SYSTEM.
      These names are specified when STATE-SPACE's class is defined,
      and is typically a keyword (e.g., :proposition or :finite-domain).
      Name :DEFAULT indicates what ever is specified as the default variable type.

    + NAME is any sexp, used to refer to variable.

    + SOURCE is any sexp, denoting the creator of the variable.

     This function returns the newly created variable."))


(defmethod new-variable :around
    ((state-space cs-essential-state-space) &key &allow-other-keys)

  "=> variable object.
   Creates a new variable for STATE-SPACE,
   which is described by VARIABLE-DESCRIPTION,
   and whose source is SOURCE.
   See defgeneric for details.

   This :around method prints trace messages."

  (let ((variable (call-next-method)))

    (debug-print-for :cs t "Created variable ~A for ~A."
                     variable state-space)

    ;; Return the new variable.
    variable))

;;; Fix:
;;; o If no variable :NAME is provided, generate a name.
(defmethod new-variable ((state-space cs-essential-state-space)
                         &rest variable-description
                         &key (type :default) (source nil) &allow-other-keys)

  "=> variable object.
   Creates a new variable for STATE-SPACE,
   which is described by VARIABLE-DESCRIPTION,
   and whose source is SOURCE.
   See defgeneric for details."

  (debug-print-for :cs t "Creating variable of type ~a for ~a."
                   type state-space)

  (let ((variable-class (variable-type-class state-space type)))

    (when (eql variable-class :UNRECOGNIZED-TYPE)
      (error "~a is not a defined variable-type name for ~a."
             type state-space))

    (check-valid-variable-class! state-space type variable-class
                                 :instantiating-new-variable)

    (apply 'make-instance
           variable-class
           :state-space state-space
           :source source
           (remove-from-plist variable-description :source))))
