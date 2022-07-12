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
;;;                Support Methods for Checking In Consistency
;;;         provided by subclass of Essential-Constraint-System
;;;
;;; ***********************************************************************

(defgeneric update-inconsistent! (constraint-system &key
                                                      perform-search?
                                                      derive-good?
                                                      save-learned-clauses?
                                                      &allow-other-keys)
  (:documentation
   "=> Called for effect.
    Update inconsistency to reflect the current set of inserted constraints of CONSTRAINT-SYSTEM.
    Records consistency and any discovered good with CONSTRAINT-SYSTEM.

    When possible, update is performed incrementally, based on changes
    to the current set of inserted constraints.

    + CONSTRAINT-SYSTEM is a essential-constraint-system object.

    + If PERFORM-SEARCH? is TRUE, and propagation is consistent,
      then if CONSTRAINT-SYSTEM supports search, continues with a full
      search-based satisfiability test.

    + If DERIVE-GOOD? is True, then produces the computations and data
      structures requied to extract a good, when this functionality is supported.

    + If SAVE-LEARNED-CLAUSES? is True, then saves learned conflicts
      between successive invocations, when this functionality is supported."))

(defgeneric extract-good (constraint-system &key &allow-other-keys)
  (:documentation
   "=> (LIST essential-constraint)
    Returns a subset of the inserted constraints of constraint-system
    that UPDATE-INCONSISTENT! has determined to ensure consistency.
    + CONSTRAINT-SYSTEM is a state constraint-system object that UPDATE-INCONSISTENT!
      has determined to be consistent for the current assignment.

    Assumes that update-inconsistent! has been called since the last time
    constraints or assignments have been changed."))

;;; ***********************************************************************
;;;
;;;                Dummy Methods
;;;
;;; ***********************************************************************

(defmethod update-inconsistent! ((constraint-system essential-constraint-system) &key &allow-other-keys)
  "=> Called for effect.
   Update consistency for the current inserted constraints of CONSTRAINT-SYSTEM.
   Records within CONSTRAINT-SYSTEM, consistency and any discovered good.

   See generic function for documentation."
  (error "UPDATE-INCONSISTENT! not implemented for ~a." constraint-system))

(defmethod extract-good ((constraint-system essential-constraint-system) &key &allow-other-keys)
  "=> (LIST essential-constraint)
   Returns a subset of the inserted constraints of constraint-system
   that UPDATE-INCONSISTENT! has determined to ensure consistency.
   + CONSTRAINT-SYSTEM is a state constraint-system object that UPDATE-INCONSISTENT!
     has determined to be consistent for the current assignment."
  (error "EXTRACT-GOOD not implemented for subclass of essential-constraint-system."))
