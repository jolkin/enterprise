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
;;;                Finite Domain Variable Objects
;;;
;;; ***********************************************************************

;;; To Do:
;;; o Is the slot 'order' used?
;;;   - (taken from STN, used by dynamic scheduling?)?
;;;   - If so, comment in the docstring how it is used.
;;;   - If not, remove.

;;; Fix:
;;; o state-variable -> cs-variable -> cs-finite-domain-variable by callers.
(defclass cs-finite-domain-variable (cs-essential-variable)

  ((domain
    :initarg :domain
    :accessor cs-variable-domain

    :documentation "A list of possible values that may be
                    assigned to FINITE-DOMAIN-VARIABLE.")

   (assignment-type
    :allocation :class
    :initform +cs-assignment-class+
    :documentation "Class used to instantiate assignments.")

   (assignments
    :initform '()
    :accessor cs-variable-assignments
    :documentation "A list of assignment objects, one for
                    each element of variable's domain.
                    Maintained in the same order as domain."))

  (:documentation "Object holds information associated with a finite domain variable."))


;;;   ***
;;;   *** Creating Instances of Cs Finite Domain Variables
;;;   ***

;;; To Do:
;;; o ORDER does not appear to be used, and has been commented out.
;;;   - Determine its original purpose within ITC.
;;;   - If useful, document its purpose.
;;;   - If not useful, delete from initialize and
;;;     defclass of cs-finite-domain-variable.

;;; o Improve trace messages. Use Eric's updated system.

(defmethod initialize-instance :after ((variable cs-finite-domain-variable)
                                       &key &allow-other-keys)

  "=> Called for effect.
   Creates a new finite domain variable object,
   associated with STATE-SPACE, which ranges
   over finite DOMAIN.
   + NAME is any lisp object, denoting a variable,
   + DOMAIN is a list of values that the variable may take on.
   + SOURCE is the object that created variable, and
   + STATE-SPACE is a cs-state-space object that variable is part of.
   Creates a list of assignment objects for STATE-SPACE denoting the
   possible assignments of variable to an element of its domain."

  (with-slots  (name domain)
      variable

    ;; (setf order (hash-table-count (cs-variable-ht state-space)))

    (debug-print-for
     :CS t "Associate domain ~a with variable ~a." domain name)

    (instantiate-variable-domain! variable domain))

  T)


;;;   ***
;;;   *** Creating Instances of Finite Domain Variable Domains
;;;   ***

(defgeneric instantiate-variable-domain! (variable domain)

  (:documentation
   "=> Called for effect.
    Augments VARIABLE,
    with a set of assignment objects, corresponding to DOMAIN.
    + VARIABLE is an instance of cs-finite-domain-variable.
    + DOMAIN is a list of values that variable may take on."))

(defmethod instantiate-variable-domain!
    ((variable cs-finite-domain-variable) domain)

  "=> Called for effect.
   Augments VARIABLE,
   with a set of assignment objects, corresponding to DOMAIN.
   + VARIABLE is an instance of a cs finite domain variable.
   + DOMAIN is a list of values that variable may take on."

  (with-slots (assignments assignment-type state-space) variable

    ;; (format t "~2% For variable ~a of type ~a, instantiating assignments of type ~a."
    ;;         variable (type-of variable) assignment-type)
    (setf assignments
          (loop for value in domain
             collecting (make-instance assignment-type
                                       :variable variable
                                       :value value
                                       :state-space state-space
                                       :source `(domain-of ,variable)))))

  'T)


;;;   ***
;;;   *** Testing Finite-domain Variable Domains
;;;   ***

(defgeneric value-in-domain? (variable value)
  (:documentation "=> T or nil.
                   Returns T iff VALUE is an element of the domain of VARIABLE.
                   + VARIABLE is a cs finite domain variable object.
                   + VALUE is an sexpression that might denote a value in
                     VARIABLE's domain."))

(defmethod value-in-domain?
    ((variable cs-finite-domain-variable) value)

  "=> T or nil.
   Returns T iff VALUE is an element of the domain of finite-domain VARIABLE.
   See defgeneric for details."

  (member value
          (cs-variable-domain variable)))
