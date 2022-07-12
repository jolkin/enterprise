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

;;; FIX:
;;; o mtu::declare-debug-print-system!
;;;   has been exported from MTU in its package definition,
;;;   and included in :BFIG.  Why isn't the function external (: vs ::)
;;;   and why isn't it part of :ITC?

(mtu::declare-debug-print-system! :CS)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                To Do
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Fix:
;;; o Check out stn-consistent?, and make sure that it maps to
;;;   consistent? properly.  Use the interface function consistent?
;;;   in tests.

;;; o Fix Consistent? and externalize-conflict.
;;;   - rewrite consistent? for isat.
;;;   - change the documentation for externalize-conflict and key,
;;;     specifying that key returns *true* if the element is to be ignored.
;;      Currently it says nil, but the implementation assumes *true*.
;;;   - make sure that externalize removes redundant elements, if so required.

;;; o When conflict is nil, it is interpreted as the current
;;;   state being the conflict.  However, couldn't nil denote the
;;;   conflict of empty assignments, in which case everything is
;;;   inconsistent?  Check and correct this.


;;; To Do:

;;; o Incorporate explanation mixin into ITC.

;;; o Incorporate explanation mixin into ISAT.

;;; o Create an essential-constraint[-system] class with finite
;;;   domain state variables, implement :around methods for
;;;   interface functions assert!, unassert! assign! and unassign!,
;;;   and incorporate into ISAT and ITC.

;;; o Add ! to the names for insert-constraint and remove-constraint,
;;;   and update callers: ITC, ISAT and OPSAT.

;;; o For consistent? Rethink a uniform representation for returned conflicts and the
;;;   Key function.
;;;   - Should the elements of a conflict always be constraints?  In this
;;;     In this case an assignment object needs to be a specialization of
;;;     a constraint.  Alternatively, the elements of a conflict can either be
;;;     be constraints or assignments.  Either way, there needs to be "essential-"
;;;     classes that support this.

;;;   - Should key be a method of constraint system, or a function
;;;      supplied by the caller?  should it be a function of the conflict element
;;;      only, or constraint-system as well?

;;;   - We need a consistent way of identifying base constraints, and for
;;;     specifying whether or not they should be included in a conflict.

;;; o Cleanup externalize-conflict, by making conflict an instance of a class,
;;;   and by providing externalize-conflict (and key?) methods.


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Essential Constraint System Class
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:

;;; o The term BASE-CONSTRAINT has a different meaning in OPSAT than from
;;;   here.  This could create a name conflict when extending OPSAT to
;;;   support explanation.  We can avoid this name conflict by changine
;;;   base-constraints to required-constraints within
;;;   essential-constraint-system.

;;; o Here we say that all constraint systems should support the addition
;;;   and removal of constraints.  While we require this for most problems
;;;   solved within the MERS group, this isn't a necessary feature of all
;;;   constraint solvers.  Could separate our solvers into those that
;;;   support constraint modification and those that don't.

;;; o Document the purpose of base-constraints within essential-constraint-system.
;;;   Or is it just needed for relaxable constraint system?

(defclass Essential-Constraint-System ()

  ((name
    :initform (gentemp "CS-")
    :initarg :name
    :reader constraint-system-name

    :documentation "NAME is any lisp object or expression
                    that names constraint system.")

   (default-constraint-type-name
       :allocation :class
     :initform  +essential-constraint-class+
     :reader constraint-system-default-constraint-type-name
     :documentation "Specifies the default <constraint-type-name>,
                    such as :simple-temporal, that is used to
                    instantiate a constraint of constraint-system
                    when no type is specified.

                    Handlers for each <constraint-type-name>,
                    are specified by defining CONSTRAINT-TYPE-CLASS methods.
                    See its documentation string for details.

                    For legacy purposes only, default-constraint-type-name can be a subclass of
                    ESSENTIAL-CONSTRAINT, rather than a constraint-type-name,

                    EXCEPT if constraint-system is a subclass of
                    ESSENTIAL-MIXED-CONSTRAINT-SYSTEM. ")

   (constraints
    :initform '()
    :reader constraint-system-constraints
    :documentation "List of all constraint objects that are members of
                    CONSTRAINT SYSTEM.  Each element must be an
                    instance of essential-constraint.")

   (base-constraints
    :initform '()
    :accessor constraint-system-base-constraints
    :documentation "Constraints shared by the SAT and UNSAT constraints.")

   (sat-constraints-list
    :initform 'nil
    :accessor constraint-system-sat-constraints-list
    :documentation "List of sets of constraints, such that each set, when
                    combined with the Base constraints, define the SAT
                    condition.")

   (unsat-constraints-list
    :initform '()
    :accessor constraint-system-unsat-constraints-list
    :documentation "List of sets of constraints, such that each set, when
                    combined with the Base constraints, define the UNSAT
                    condition.")

   ;; Supported tutorial explanation / relaxation code.  Removed for now.
   ;; (base-constraints
   ;;  :initform '()
   ;;  :reader constraint-system-base-constraints
   ;;  :documentation "List of all constraint objects of system
   ;;                  in which can-be-relaxed? is marked nil.")

   ;; (relaxable-constraints
   ;;   :initform '()
   ;;   :reader constraint-system-relaxable-constraints
   ;;   :documentation "List of all constraint objects of system
   ;;                  in which can-be-relaxed? is marked True."

   (inserted-constraints
    :initform '()
    :reader constraint-system-inserted-constraints
    :documentation "List of all constraint objects that are members of
                    the constraints of CONSTRAINT SYSTEM, and are currently
                    indicated as inserted into CONSTRAINT SYSTEM.")

   (last-inconsistent?
    :documentation
    "T iff theory was determined to be inconsistent during the last call to
     update-consistent!")

   (last-conflict
    :documentation
    "If last-inconsistent? is true and consistent? was called,
     then an internal conflict, else nil.
     An internal conflict is a list of proposition objects,
     whose externally assigned truth assignment resulted in the last inconsistency.")

   (last-good
    :documentation
    "If last-inconsistent? is false and inconsistent? was called,
     then an internal conflict, else nil.
     An internal conflict is a list of proposition objects,
     whose externally assigned truth assignment resulted in the last consistency."))

  (:documentation "An essential class for all constraint systems
                   that support the basic constraint system
                   interface of creating, adding and removing contraints
                   and for querying constraint consistency."))

(defmethod print-object ((obj essential-constraint-system) stream)

  (with-slots (name) obj
    (format stream "~a" name)))

(defmethod initialize-instance :after
    ((constraint-system essential-constraint-system)
     &rest extra-args)

  "Creates a new constraint-system."

  (declare (ignore extra-args))

  (setup-constraint-system-elements! constraint-system)

  ;; Check that a valid constraint-type-name or class
  ;; is specified as a default in slote constraint-type.
  (check-valid-constraint-class! constraint-system
                                 :default
                                 (constraint-type-class constraint-system :default)
                                 :checking-new-constraint-system-class-default-initialization))

(defgeneric setup-constraint-system-elements! (constraint-system)
  (:documentation
   "=> Called for effect.
  Sets up the parts of CONSTRAINT-SYSTEM.
  + CONSTRAINT-SYSTEM is an essential-constraint-system object."))

(defmethod setup-constraint-system-elements! ((constraint-system essential-constraint-system))
  "=> Called for effect.
  Sets up the parts of CONSTRAINT-SYSTEM.
  + CONSTRAINT-SYSTEM is an essential-constraint-system object."

  T)
