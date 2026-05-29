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
;;;             Interacting with Finite Domain Variable Assignments
;;;
;;; ***********************************************************************

;;; To Do:
;;; o Assertion of false (+false+) currently has no effect for assignments.
;;;   Extend to handle this case.

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Retrieving Variable Assignment Objects
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric get-assignment (constraint-system-or-state-space variable-name value
                            &key check? create? &allow-other-keys)
  (:documentation "=> assignment object.
                   Returns an assignment object for (= VARIABLE-NAME VALUE)
                   in CONSTRAINT-SYSTEM-OR-STATE-SPACE.
                   + CONSTRAINT-SYSTEM-OR-STATE-SPACE is either a STATE-CONSTRAINT-SYSTEM
                     or a CS-STATE-SPACE object.
                   + VARIABLE-NAME must be the name OR object instance of a
                     defined variable of STATE-SPACE.
                   + VALUE must be an element of the domain of VARIABLE-NAME.
                   + CHECK?, if TRUE, then checks that (= VARIABLE-NAME VALUE)
                     is a valid assignment to a variable defined in STATE-SPACE.
                     If not, issues an error.  Defaults to T.
                   + CREATE?, if TRUE, generates  assignment if it doesn't
                     already exist.  Note, cs-state-space will typically
                     pre-enumerate all valid assignment objects.  Defaults to T.

                   Note: Internally, can use FIND-ASSIGNMENT macro when
                   variable-name and value are given, and no error error checking
                   or creation is required."))

;;; Fix:
;;; o Create? should default to nil.
;;; o Remove create, since we currently don't support it for assignments.
(defmethod get-assignment
    ((SS cs-state-space) variable-name value
     &key (check? 'T)  (create? 'T)  &allow-other-keys)

  " => cs-assignment object.
    Returns a cs assignment object for (= VARIABLE-NAME VALUE) in SS.
    See defgeneric for details."

  (declare (ignore create?))

  ;; Note: All assignments for VARIABLE-NAME are created when the
  ;;       variable is defined, hence we never need to create the
  ;;       assignment during a call to GET.

  (when (typep variable-name +cs-finite-domain-variable-class+)
    ;; Variable instance received, extract its name.
    (setq variable-name (cs-variable-name variable-name)))

  (when check?
    (unless (cs-variable-assignment? SS variable-name value :WARN)
      (error "Invalid variable assignment (= ~a ~a) for ~a."
             variable-name value SS)))

  (let ((assignment (find-cs-ss-assignment SS variable-name value) ))

    (when (null assignment)
      (if check?
          ;; If assignment object doesn't exist for a valid assignment,
          ;; it must be a bug in state-space (shouldn't happen).
          (error "No assignment object for valid assignment (= ~a ~a) of ~a, this shouldn't happen."
                 variable-name value SS)

          ;; If the assignment object doesn't exist, then for cs-state-space
          ;; the assignment must be invalid.  Might as well warn.
          (warn "Invalid variable assignment (= ~a ~a) for ~a, returning no assignment object."
                variable-name value SS)))

    assignment))


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Checking the Validity of CS Assignment
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric cs-variable-assignment?
    (state-space variable-name value &optional warn?)
  (:documentation "=> T or nil.
                   Returns True iff assignment (= VARIABLE-NAME VALUE)
                   is legal in STATE-SPACE.
                   Assignment is legal if VARIABLE-NAME names a cs
                   variable of STATE-SPACE and VALUE is an element of its domain.
                   + STATE-SPACE is a cs-state-space object.
                   + VARIABLE-NAME is an sexpression, denoting a variable
                     defined in state-space.
                   + VALUE is an sexpression denoting an element of the domain
                     of that variable.
                   + If WARN? is True and assignment is invalid, prints warning messages."))

(defmethod cs-variable-assignment?
    ((SS cs-state-space) variable-name value
     &optional (warn? T))

  "=> T or nil.
   Returns True iff assignment (= VARIABLE-NAME VALUE) is valid in SS.
   See defgeneric for details."

  (let ((assignment? T)
        (variable
         (find-cs-ss-variable SS variable-name)))

    (when (null variable)
      (setq assignment? nil)
      (when warn?
        (warn "Variable ~A, being assigned ~A, is not a defined ~
               variable for constraint system ~A"
              variable-name value SS)))

    (unless (value-in-domain? variable value)

      (setq assignment? nil)
      (when warn?
        (warn "Value ~A, appearing in an assignment to variable ~A, ~
             is not a member of ~A 's domain, for state-space ~A."
              value variable variable SS)))

    (values assignment?)))


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Interface: Assigning a Value to a Variable.
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; The following user functions are equivalent to assert! and unasert!,
;;; but take a variable name and value, rather than an assignment object.

(defmethod assign! ((SS cs-state-space) variable-name value
                    &optional (truth-value +true+) (source nil))

  "=> T or nil.
   Makes assignment (= VARIABLE-NAME VALUE) have TRUTH-VALUE in SS
   based on SOURCE.  Issues error when invalid assertion.
   Return T when successful.
   See defgeneric for details."

  (let ((assignment (get-assignment ss variable-name value
                                    :check? T :create? nil)))
    (unless (truth-value? truth-value)
      (error "Invalid truth value ~a when assigning (= ~a ~a)."
             truth-value variable-name value))
    (assert! SS assignment truth-value source)

    T))


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Interface: Unassigning a Value to a Variable.
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod unassign! ((SS cs-state-space) variable-name value
                      &optional (truth-value +true+) (source nil))

  "Removes TRUTH-VALUE for assignment (= VARIABLE-NAME VALUE) in SS,
   based on SOURCE.  Issues error when invalid assertion.
   Return T when successful.
   See defgeneric for details."

  (let ((assignment (get-assignment SS variable-name value
                                    :check? T :create? nil)))
    (unless (truth-value? truth-value)
      (error "Invalid truth value ~a when unassigning (= ~a ~a)."
             truth-value variable-name value))
    (unassert! SS assignment truth-value source)

    T))
