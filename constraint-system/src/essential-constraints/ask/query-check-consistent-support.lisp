;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014-15 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

;;; Last updated June 22nd, 2015.

(in-package :CS)

;;; ***********************************************************************
;;;
;;;                Support Methods for Checking Consistency
;;;         provided by subclass of Essential-Constraint-System
;;;
;;; ***********************************************************************

;;; Important:  All subclasses of essential-constraint-system and
;;;             their elements, MUST implement the following methods:

(defgeneric initialize! (constraint-system)
  (:documentation
   "Resets CONSTRAINT-SYSTEM to its initial state, in preparation for inference.
    + CONSTRAINT-SYSTEM is an essential-constraint-system object."))

(defgeneric update-consistent! (constraint-system &key
                                                    perform-search?
                                                    derive-conflict?
                                                    save-learned-clauses?
                                                    &allow-other-keys)
  (:documentation
   "=> Called for effect.
    Update consistency to reflect the current set of inserted constraints in CONSTRAINT-SYSTEM.
    Records consistency and any discovered conflict within CONSTRAINT-SYSTEM.

    Typically, update is performed incrementally, based on changes to the current
    set of inserted constraints.

    + CONSTRAINT-SYSTEM is a essential-constraint-system object.

    + If PERFORM-SEARCH? is TRUE, and propagation is consistent,
      then if CONSTRAINT-SYSTEM supports search, continues with a full
      search-based satisfiability test.

    + If DERIVE-CONFLICT? is True, then produces the computations and data
      structures requied to extract a conflict, when this functionality is supported.

    + If SAVE-LEARNED-CLAUSES? is True, then saves learned conflicts
      between successive invocations, when this functionality is supported."))

(defgeneric lookup-inconsistent? (constraint-system)
  (:documentation
   "=> T or nil.
    Looks up the results of the last call to UPDATE-(INCONSISTENT!.
    Returns T iff the last call to UPDATE-(IN)CONSISTENT! determined that the
    set of inserted constraints in CONSTRAINT-SYSTEM is inconsistent.
    + CONSTRAINT-SYSTEM is a constraint-system object.

    Assumes that update-(in)consistent! has been called since the last time assignments
    have been changed."))

(defgeneric extract-conflict (constraint-system &key &allow-other-keys)
  (:documentation
   "=> (LIST essential-constraint)
    Returns a subset of the inserted constraints of constraint-system
    that UPDATE-CONSISTENT! has determined to be mutually inconsistent.
    + CONSTRAINT-SYSTEM is a state constraint-system object that UPDATE-CONSISTENT!
      has determined to be inconsistent for the current assignment.

    Assumes that update-consistent! has been called since the last time
    constraints or assignments have been changed."))

;;; ***********************************************************************
;;;
;;;                Dummy Methods
;;;
;;; ***********************************************************************

(defmethod initialize! ((constraint-system essential-constraint-system))
  "Resets CONSTRAINT-SYSTEM to its initial state, before inference.
   + CONSTRAINT-SYSTEM is a essential-constraint-system object."
  (error "INITIALIZE! not implemented for ~a." constraint-system))

(defmethod update-consistent! ((constraint-system essential-constraint-system) &key &allow-other-keys)
  "=> Called for effect.
   Update consistency for the current inserted constraints of CONSTRAINT-SYSTEM.
   Records within CONSTRAINT-SYSTEM, consistency and any discovered conflict.

   See generic function for documentation."
  (error "UPDATE-CONSISTENT! not implemented for ~a." constraint-system))

(defmethod lookup-inconsistent? ((constraint-system essential-constraint-system))
  "=> T or nil.
    Looks up the results of the last call to UPDATE-CONSISTENT!.
    Returns T iff the last call to UPDATE-CONSISTENT! determined that the
    set of inserted constraints in CONSTRAINT-SYSTEM is inconsistent.
    + CONSTRAINT-SYSTEM is a essential-constraint-system object.
    Assumes that update-consistent! has been called since the last time assignments
    have been changed."
  (error "LOOKUP-INCONSISTENT? not implemented for ~a." constraint-system))

(defmethod extract-conflict ((constraint-system essential-constraint-system) &key (warn? T) &allow-other-keys)
  "=> (LIST essential-constraint)
   Returns a subset of the inserted constraints of constraint-system
   that UPDATE-CONSISTENT! has determined to be mutually inconsistent.
   + CONSTRAINT-SYSTEM is a state constraint-system object that UPDATE-CONSISTENT!
     has determined to be inconsistent for the current assignment."

  (when warn?
    (cerror "EXTRACT-CONFLICT not implemented for ~a. Continue or pass in warn? = T ~
             to extract using linear search" constraint-system))

  ;; We will only reach here if no other conflict extract has been implemented.

  (extract-conflict-by-linear-search constraint-system))

(defgeneric extract-conflict-by-linear-search
    (constraint-system &key &allow-other-keys)
  (:documentation
   "=> (LIST essential-constraint)
   Returns a subset of the inserted constraints of constraint-system
   that UPDATE-CONSISTENT! has determined to be mutually inconsistent.
   + Identifies the conflict through a simple linear search.

   + CONSTRAINT-SYSTEM is a state constraint-system object that UPDATE-CONSISTENT!
     has determined to be inconsistent for the current assignment. "))

(defmethod extract-conflict-by-linear-search
    ((constraint-system essential-constraint-system) &key &allow-other-keys)
  "=> (LIST essential-constraint)
   Returns a subset of the inserted constraints of constraint-system
   that UPDATE-CONSISTENT! has determined to be mutually inconsistent.
   + Identifies the conflict through a simple linear search.
   See defgeneric."

  ;; This implements a standard linear search algorithm for extracting conflicts.
  ;; You can find this conflict extraction subroutine described in:
  ;; 'Discovery of Minimal Unsatisfiable Subsets of
  ;; Constraints Using Hitting Set Dualization' by James Bailey and Peter
  ;; Stuckey, Volume 3350 of LNCS, pp 174-186

  ;; 1. Iterate the constraint, c, through the given constraint system:
  ;; 1a. remove the constraint, c, from the constraint system;
  ;; 1b. check the consistency of the constraint-system;
  ;; 1c. if cs is still inconsistent, do nothing;
  ;; 1d. if cs becomes consistent, put c back to it.
  ;; 2. Once the iternation completes, whatever remain in cs is a minimal conflict.

  (let ((removed-constraints (list))
        (new-conflict (list)))

    (loop for inserted-constraint in (constraint-system-inserted-constraints constraint-system)
       do
         (remove-constraint constraint-system inserted-constraint)
         (update-consistent! constraint-system)
         (if (lookup-inconsistent? constraint-system)
             (progn
               ;; The constraint system is still inconsistent
               ;; even without this constraint.
               ;; No need to put it back, record it as a removed
               ;; constraint.
               (push inserted-constraint removed-constraints))

             (progn
               ;; The constraint system is consistent now without
               ;; this inserted constraint. Put it back since it is
               ;; essential for the inconsistency, and must be part of the
               ;; conflict we are looking for.
               (push inserted-constraint new-conflict)
               (insert-constraint constraint-system inserted-constraint))))

    ;; After the iteraction, whatever remains in the constraint system form a
    ;; minimal conflict.

    ;; Return the conflict.

    ;; And restore the original state of the constraint system by
    ;; inserting every constraint back.

    (loop for removed-constraint in removed-constraints
       do
         (insert-constraint constraint-system removed-constraint))

    new-conflict))
