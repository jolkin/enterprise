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


;;; This file contains routines for incrementally building up
;;; sets of constraints to be tested for (in)consistency.

;;; Note: While these routines are provided, they are currently not used.


;;; Interface Functions:

;;; Adding Sat / UnSat Constraints
;;; o push-sat-constraints
;;; o push-unsat-constraints

;;; Building a Sat Constraint Set Via Multiple Calls:
;;; o start-sat-constraints-set
;;; o add-sat-constraints-to-top

;;; Building an UnSat Constraint Set Via Multiple Calls:
;;; o start-unsat-constraints-set
;;; o add-unsat-constraints-to-top


;;; The following Interface functions are removed:

;;; Removing Sat / Unsat Constraints
;;; o pop-sat-constraints-from-top
;;; o clear-sat-constraints
;;; o pop-unsat-constraints-from-top
;;; o clear-unsat-constraints

;;; They need to be updated to decached learned clauses
;;; that are derived from removed constraints.


;;;
;;; Incrementally Adding Sat Constraints
;;;

(defgeneric push-sat-constraints (constraint-system
                                  sat-constraint-descriptions
                                  &key source check? &allow-other-keys)
  (:documentation
   "=> (LIST CONSTRAINT-OBJECT)
    Adds the constraints described by SAT-CONSTRAINT-DESCRIPTIONS
    as a NEW top set of sat-constraints for CONSTRAINT-SYSTEM,
    justified by SOURCE.

    Returns the list of internalized constraints corresponding to
    SAT-CONSTRAINT-DESCRIPTIONS.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect.

    + SAT-CONSTRAINT-DESCRIPTIONS is a list of constraint descriptions.

    Recall that for each set of SAT-CONSTRAINTS, the solutions generated
    must satisfy the union of BASE-CONSTRAINTS and SAT-CONSTRAINTS."))

(defmethod push-sat-constraints ((constraint-system essential-constraint-system)
                                 sat-constraint-descriptions
                                 &key (source :none) (check? nil) &allow-other-keys)

  "=> (LIST CONSTRAINT-OBJECT)
   Adds the constraints described by SAT-CONSTRAINT-DESCRIPTIONS
   as a NEW top set of sat-constraints for CONSTRAINT-SYSTEM,
   justified by SOURCE.
   See defgeneric for details."

  (let ((interned-constraints
         (new-constraints constraint-system sat-constraint-descriptions
                          :source  source :check? check?))
        (existing-constraint-list
         (constraint-system-sat-constraints-list constraint-system)))

    (cond ((or (null existing-constraint-list)
               (eql existing-constraint-list
                    :no-sat-constraints))

           ;; No sets of sat constraints have been added yet,
           ;; Add constraints as the first set.
           (setf (constraint-system-sat-constraints-list constraint-system)
                 (list interned-constraints)))

          (:otherwise

           ;; One or more sets of sat constraints exist,
           ;; add constraints to the top (most recent) set.
           (push interned-constraints
                 (constraint-system-sat-constraints-list constraint-system))))

    interned-constraints))


(defgeneric start-sat-constraints-set! (constraint-system
                                        &key source check? &allow-other-keys)
  (:documentation
   "=> ()
    Starts a NEW top set of sat-constraints for CONSTRAINT-SYSTEM,
    This set contains no constraints.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect.

    Returns the newly created set."))

(defmethod start-sat-constraints-set! ((constraint-system essential-constraint-system)
                                       &key (source :none) (check? nil) &allow-other-keys)

  "=> ()
   Starts a NEW top set of sat-constraints for CONSTRAINT-SYSTEM,
   This set contains no constraints.
   See defgeneric for details."

  (push-sat-constraints constraint-system '() :source source :check? check?))

(defgeneric add-sat-constraints-to-top (constraint-system
                                        sat-constraint-descriptions
                                        &key source check? &allow-other-keys)
  (:documentation
   "=> (LIST CONSTRAINT-OBJECT)
    Adds the constraints described by SAT-CONSTRAINT-DESCRIPTIONS
    to the EXISTING top set of sat-constraints for CONSTRAINT-SYSTEM,
    justified by SOURCE.

    Returns the complete, top set of internalized sat constraints.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect.

    + SAT-CONSTRAINT-DESCRIPTIONS is a list of constraint descriptions.

    Recall that for each set of SAT-CONSTRAINTS, the solutions generated
    must satisfy the union of BASE-CONSTRAINTS and SAT-CONSTRAINTS."))

(defmethod add-sat-constraints-to-top ((constraint-system essential-constraint-system)
                                       sat-constraint-descriptions
                                       &key (source :none) (check? nil) &allow-other-keys)

  "=> (LIST CONSTRAINT-OBJECT)
   Adds the constraints described by SAT-CONSTRAINT-DESCRIPTIONS
   to the EXISTING top set of sat-constraints for CONSTRAINT-SYSTEM,
   justified by SOURCE.
   See defgeneric for details."

  (let ((interned-constraints
         (new-constraints constraint-system sat-constraint-descriptions
                          :source  source :check? check?))
        (existing-constraint-list
         (constraint-system-sat-constraints-list constraint-system)))

    (cond ((or (null existing-constraint-list)
               (eql existing-constraint-list
                    :no-sat-constraints))

           ;; No sets of sat constraints have been added yet,
           ;; Add constraints as the first set.
           (setf (constraint-system-sat-constraints-list constraint-system)
                 (list interned-constraints))

           ;; Return the top constraint set.
           interned-constraints)

          (:otherwise

           ;; One or more sets of sat constraints exist,
           ;; add constraints to the top (most recent) set,
           ;; and return the augmented top set.
           (setf (first existing-constraint-list)
                 (nconc interned-constraints
                        (first existing-constraint-list)))))))

;;;
;;; Incrementally Adding UnSat Constraints
;;;

(defgeneric push-unsat-constraints (constraint-system
                                    unsat-constraint-descriptions
                                    &key source check? &allow-other-keys)
  (:documentation
   "=> (LIST CONSTRAINT-OBJECTS)
    Adds the constraints described by UNSAT-CONSTRAINT-DESCRIPTIONS
    as a NEW top set of unsat-constraints for CONSTRAINT-SYSTEM,
    justified by SOURCE.

    Returns the list of internalized constraints corresponding to
    UNSAT-CONSTRAINT-DESCRIPTIONS.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect.

    + UNSAT-CONSTRAINT-DESCRIPTIONS is a list of constraint descriptions.

    Recall that for each set of UNSAT-CONSTRAINTS,the solutions
    generated must inconsistent with the union of BASE-CONSTRAINTS
    and UNSAT-CONSTRAINTS."))

(defmethod push-unsat-constraints ((constraint-system essential-constraint-system)
                                   unsat-constraint-descriptions
                                   &key (source :none) (check? nil) &allow-other-keys)

  "=> (LIST CONSTRAINT-OBJECTS)
   Adds the constraints described by UNSAT-CONSTRAINT-DESCRIPTIONS
   as a NEW top set of unsat-constraints for CONSTRAINT-SYSTEM,
   justified by SOURCE.
   See defgeneric for details."

  (let ((interned-constraints
         (new-constraints constraint-system unsat-constraint-descriptions
                          :source  source :check? check?))
        (existing-constraint-list
         (constraint-system-unsat-constraints-list constraint-system)))

    (cond ((or (null existing-constraint-list)
               (eql existing-constraint-list
                    :no-unsat-constraints))

           ;; No sets of sat constraints have been added yet,
           ;; Add constraints as the first set.
           (setf (constraint-system-unsat-constraints-list constraint-system)
                 (list interned-constraints)))

          (:otherwise

           ;; One or more sets of sat constraints exist,
           ;; add constraints to the top (most recent) set.
           (push interned-constraints
                 (constraint-system-unsat-constraints-list
                  constraint-system))))

    interned-constraints))


(defgeneric start-unsat-constraints-set! (constraint-system
                                          &key source check? &allow-other-keys)
  (:documentation
   "=> (list CONSTRAINT-OBJECTS)
    Starts a NEW top set of unsat-constraints for CONSTRAINT-SYSTEM.
    This new set contains no constraints.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect.

    Returns the newly created set of UNSAT-CONSTRAINTS."))

(defmethod start-unsat-constraints-set! ((constraint-system essential-constraint-system)
                                         &key (source :none) (check? nil) &allow-other-keys)

  "()
   Starts and returns a NEW top set of unsat-constraints for CONSTRAINT-SYSTEM.
   This new set contains no constraints.
   See defgeneric for details."

  (push-unsat-constraints '() constraint-system :source source :check? check?))

(defgeneric add-unsat-constraints-to-top (constraint-system
                                          unsat-constraint-descriptions
                                          &key source check? &allow-other-keys)
  (:documentation
   "=> (LIST UNSAT-CONSTRAINT-OBJECT)
    Adds the constraints described by UNSAT-CONSTRAINT-DESCRIPTIONS
    to the EXISTING top set of unsat-constraints-list for CONSTRAINT-SYSTEM,
    justified by SOURCE.

    Returns the complete, top set of internalized unsat constraints.

    + SOURCE is any sexp, denoting the creator of the constraint.

    + CHECK?  If T and implemented, checks that constraint is of the
      proper form and warns or flags an error if incorrect.

    + UNSAT-CONSTRAINT-DESCRIPTIONS is a list of constraint descriptions.

    Recall that for each set of UNSAT-CONSTRAINTS,the solutions
    generated must inconsistent with the union of BASE-CONSTRAINTS
    and UNSAT-CONSTRAINTS."))

(defmethod add-unsat-constraints-to-top ((constraint-system essential-constraint-system)
                                         unsat-constraint-descriptions
                                         &key (source :none) (check? nil) &allow-other-keys)

  "=> (LIST UNSAT-CONSTRAINT-OBJECT)
   Adds the constraints described by UNSAT-CONSTRAINT-DESCRIPTIONS
   to the EXISTING top set of unsat-constraints-list for CONSTRAINT-SYSTEM,
   justified by SOURCE.  Returns the complete, top set of internalized
   unsat constraints.
   See defgeneric for details."

  (let ((interned-constraints
         (new-constraints constraint-system unsat-constraint-descriptions
                          :source  source :check? check?))
        (existing-constraint-list
         (constraint-system-unsat-constraints-list constraint-system)))

    (cond ((or (null existing-constraint-list)
               (eql existing-constraint-list
                    :no-unsat-constraints))

           ;; No sets of sat constraints have been added yet,
           ;; Add constraints as the first set.
           (setf (constraint-system-unsat-constraints-list constraint-system)
                 (list interned-constraints))

           ;; Return the top constraint set.
           interned-constraints)

          (:otherwise

           ;; One or more sets of sat constraints exist,
           ;; add constraints to the top (most recent) set,
           ;; and return the augmented top set.
           (setf (first existing-constraint-list)
                 (nconc interned-constraints
                        (first existing-constraint-list)))))))

;;;
;;; Removing Sat / UnSat Constraints
;;;

;;; FIX:
;;; o The following POP-* and CLEAR-* functions will not behave correctly,
;;;   because they will leave in place conflicts that were derived from the
;;;   constraints that are being removed.
;;;   There are three possible repairs:
;;;      - Decache all conflicts, and start learning them again.
;;;      - Have the conflicts conditioned on the observables, or more generally
;;;        any variables that activate and deactive constraints.
;;;      - Decache conflicts (and constraints) selectively when these
;;;        "activation" variables are permanently removed or permanently fixed
;;;        to a value.

;; (defgeneric pop-sat-constraints-from-top (constraint-system)
;;   (:documentation
;;    "=> (list constraint-objects)
;;     Removes the top set of sat constraints from CONSTRAINT-SYSTEM.
;;     Returns the internalized list of constraints that have been
;;     removed."))

;; (defmethod pop-sat-constraints-from-top ((constraint-system essential-constraint-system))

;;   "=> (list constraint-objects)
;;    Removes the top set of sat constraints from CONSTRAINT-SYSTEM.
;;    Returns the internalized list of constraints that have been
;;    removed."

;;   (error "pop-sat-constraints-from-top will not work correctly.  ~
;;           It will leave in place conflicts that are no longer valid.")
;;   ;; Fix: Repair style warning.
;;   (pop (constraint-system-sat-constraints-list constraint-system)))

;; (defgeneric clear-sat-constraints! (constraint-system)
;;   (:documentation
;;    "=> :NO-SAT-CONSTRAINTS.
;;    Removes ALL sets of sat-constraints for CONSTRAINT-SYSTEM,
;;    setting its value to :NO-SAT-CONSTRAINTS."))

;; (defmethod clear-sat-constraints! ((constraint-system essential-constraint-system))

;;   "=> :NO-SAT-CONSTRAINTS.
;;    Removes ALL sets of sat-constraints for CONSTRAINT-SYSTEM,
;;    setting its value to :NO-SAT-CONSTRAINTS."
;;   (error "Deprecated becaues of conflict learning.")
;;   (setf (constraint-system-sat-constraints-list constraint-system)
;;         :no-sat-constraints))

;; (defgeneric pop-unsat-constraints-from-top (constraint-system)
;;   (:documentation
;;    "=> (list UNSAT-CONSTRAINT)
;;     Removes the top set of unsat constraints from CONSTRAINT-SYSTEM.
;;     Returns the internalized list of constraints that have been
;;     removed."))

;; (defmethod pop-unsat-constraints-from-top ((constraint-system essential-constraint-system))

;;   "=> (list UNSAT-CONSTRAINT)
;;    Removes the top set of unsat constraints from CONSTRAINT-SYSTEM.
;;    Returns the internalized list of constraints that have been
;;    removed."

;;   (error "pop-unsat-constraints-from-top will not work correctly.  ~
;;           It will leave in place conflicts that are no longer valid.")
;;   ;; Fix:  Address style warning.
;;   (pop (constraint-system-unsat-constraints-list constraint-system)))

;; (defgeneric clear-unsat-constraints! (constraint-system)
;;   (:documentation
;;    "=> :NO-UNSAT-CONSTRAINTS.
;;    Removes ALL sets of unsat-constraints for CONSTRAINT-SYSTEM,
;;    setting its value to :NO-UNSAT-CONSTRAINTS.
;;    Returns :NO-UNSAT-CONSTRAINTS."))

;; (defmethod clear-unsat-constraints! ((constraint-system essential-constraint-system))

;;   "=> :NO-UNSAT-CONSTRAINTS.
;;    Removes ALL sets of unsat-constraints for CONSTRAINT-SYSTEM,
;;    setting its value to :NO-UNSAT-CONSTRAINTS.
;;    Returns :NO-UNSAT-CONSTRAINTS."
;;   (error "Deprecated because of conflict learning.")
;;   (setf (constraint-system-unsat-constraints-list constraint-system)
;;         :no-unsat-constraints))
