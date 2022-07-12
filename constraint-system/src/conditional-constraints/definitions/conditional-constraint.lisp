;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;; To Do:
;;; o Error Check when Creating Constraints:
;;;   When creating a constraint, check for ill-formed guards and flag an error if ill-formed.
;;;   - Flag an error on a guard that is not +true+ or a list of zero or more assignments.
;;;     For example, a symbol, or a list of elements that do not denote assignments.
;;;   - Flag an error if an assignment expression does not denote a DEFINED variable
;;;     and one of its domain elements.
;;;   - Pull out separate functions for checking well-formed assignments.

;;; o Create Proposition-Description Methods for Guards and Assignments:
;;;   - Need to make guards classes, rather than lists, to support
;;;     methods on guards.

;;; o Allow guards to be state assignment objects, as in CanGen's state-space.
;;; o Generalize Guards:
;;;   - Allow guards to have negated assignments.
;;;     - Generalize how we determine if a guard is satisfied.
;;;     - CC-GUARD-TO-CV-ASSIGNMENT-W-TRUTH-DESCRIPTION
;;;       seems to suggest that assignments can be assigned
;;;       positive or negative truth values, but this is not

;;; ***********************************************************************
;;;
;;;                Conditional Constraint Object
;;;
;;; ***********************************************************************

(defclass conditional-constraint (state-constraint)

  ((guard
    :initarg :guard
    :accessor constraint-guard
    :initform '()
    :documentation "List of zero or more (conditional-variable) cv-assignment objects,
                    representing a logical conjunction.

                    If constraint is inserted, then for it to be active, guard must be null or
                    each of its assignments must be asserted.

                    As an init arg, :GUARD must be +true+ or a list of zero or more
                    ASSIGNMENTS, where
                      ASSIGNMENT := a conditional-variable-assignment object or
                                   an expression (= VARIABLE VALUE), where
                      VARIABLE := a defined conditional-variable object or name,
                      VALUE := an element of VARIABLE's domain. ")

   (active?
    :initform nil
    :documentation "True iff constraint is not removed and guard is satisfied."))

  (:documentation "An extension of the state-constraint class to conditional constraints.
                   A conditional constraint includes a guard condition over conditional variables,
                   used to activate and deactivate constraints."))

;;;   ***
;;;   *** Creating a New Instance of a Constraint
;;;   ***

;;; Note: Supports guards with multiple assignments.
(defmethod initialize-instance :after
    ((conditional-constraint conditional-constraint)
     &rest extra-args)

  "Creates a new conditional constraint, with associated guard
   condition comprised of assignments to zero or more conditional variables.
   The guard is used to activate and deactivate constraint."

  (declare (ignore extra-args))

  ;; Note that this function does not initialize any of the status
  ;; slots of the constraint.  This is performed when the constraint
  ;; is inserted into the network.

  ;; (debug-print-for
  ;;  :CS t "Creating constraint ~a." extra-args)

  (with-slots (guard constraint-system) conditional-constraint
    (with-slots (state-space) constraint-system
      ;; Record the assignments corresponding to guard.

      (cond ((or (eql guard +true+)
                 (null guard))

             (setf guard '()))

            (:otherwise
             ;; For backwards compatibility:
             ;;   Legacy encodings represented guard as an assignment
             ;;   rather than a list of assignments.
             ;;   Re-encode as a list.
             (unless (listp (first guard))
               (setq guard (list guard)))

             ;; Convert to a list of assignment objects.
             (setf guard (loop
                            with assignment-object
                            with gvariable
                            with gvalue
                            for assignment in guard
                            ;; Get assignment object associated with assignment.
                            ;; ASSIGNMENT := ASSIGNMENT-OBJECT | (= VARIABLE VALUE)
                            ;; VARIABLE := VARIABLE-OBJECT | VARIABLE-NAME of a variable object.
                            ;; VALUE := value in the domain of defined VARIABLE.

                            do (cond ((typep assignment +conditional-variable-assignment-class+)
                                      (setf assignment-object assignment))

                                     (:otherwise
                                      (setq gvariable (assignment-variable assignment)
                                            gvalue (assignment-value assignment))

                                      (when (typep gvariable +conditional-variable-class+)
                                        (setf gvariable (cs-variable-name gvariable)))

                                      (setf assignment-object
                                            (find-cs-ss-assignment state-space gvariable gvalue))))

                              (push conditional-constraint
                                    (cv-assignment-constraints assignment-object))

                            collecting assignment-object))))))
  'T)

;;;   ***
;;;   *** Checking the Activation of a Constraint
;;;   ***

(defgeneric active? (constraint)
  (:documentation "Returns true if CONSTRAINT is active.
                   For conditional constraints, depends on
                   the current assignment to conditional variables
                   CONSTRAINT's constraint system.
                   + CONSTRAINT is a constraint object."))

(defmethod active? ((cc conditional-constraint))

  "Returns true if CC is active for the current assignment to
   conditional variables of CC's constraint system.
   + CC is a conditional-constraint object."

  (and (not (constraint-removed? cc))
       (guard-satisfied? cc)))

(defgeneric guard-satisfied? (constraint)
  (:documentation "=> T or nil.
                   Returns T iff the guard of CONSTRAINT is satisfied.
                   + CONSTRAINT is a constraint object.
                   + The guard of CONSTRAINT is satisfied iff CONSTRAINT
                     is unconditional (has no guard condition),
                     or if each of CONSTRAINT's guard assignments evaluates to +true+."))

;;; Note: Assumes that guard can have multiple assignments.
(defmethod guard-satisfied? ((cc conditional-constraint))

  "=> T or nil.
   Returns T iff the guard of CC is satisfied.
   + CC is a conditional-constraint object.
   + The guard of CC is a list of assignment objects.
     A guard is satisfied iff CC if each of its
     assignments evaluates to +true+ in the current context
     of CC's constraint system."

  (with-slots (guard) cc

    (every #'(lambda (x) (true-value? (cs-proposition-truth-value x))) guard)))

;;;   ***
;;;   *** Printing a Short Form for Constraint
;;;   ***

(defmethod print-object ((obj conditional-constraint) stream)
  "=> Called for effect.
   Prints a textual description of OBJ to STREAM.
   + OBJ is a conditonal-constraint object.
   + STREAM is a valid lisp stream."
  (with-slots (guard) obj
    (call-next-method)
    (unless (null guard)
      (format stream "<-~a" guard))))


;;;   ***
;;;   *** Generating a Constraint's Proposition Description
;;;   ***

;;; Default method defined in mtk-utils/compare.lisp

(defmethod extract-proposition-description
    ((cc conditional-constraint))

  "Return the proposition description for conditional-constraint cc."

  (format t "~% *** extract-proposition-description for conditional-constraint.")

  (with-slots (name guard) cc

    `(conditional-constraint :name ,name
                             :guard ,(extract-proposition-description-for-guard guard))))

;;; FIX:
;;; The following is a stop gap, until guard is made its own class.
(defun extract-proposition-description-for-guard (guard)
  (if (null guard)
      +true+
      (mapcar #'extract-proposition-description
              guard)))
