;;; -*- Mode:Common-Lisp; Package:ILP; Base:10 -*-

;;; Copyright (c) 2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)

;;; Last update: June 21st, 2015.

;;; ***********************************************************************
;;;
;;;           Requisite Support Methods for Checking Consistency
;;;                of Conditional Simple Temporal Networks
;;;
;;; ***********************************************************************

;;; INITIALIZE! defined in incremental-stn-consistency/initialize.lisp.

(defmethod update-consistent! ((constraint-system ITC-STN)
                               &key
                                 perform-search?
                                 derive-conflict?
                                 save-learned-clauses?
                                 &allow-other-keys)
  "=> Called for effect.
    Update the consequences of current active constraints for CONSTRAINT-SYSTEM.
    Record consistency and any discovered conflict with CONSTRAINT-SYSTEM.
    Update is performed incrementally, based on changes to the current
    set of active constraints.

    See documentation associated with generic function."
  (declare (ignore perform-search?
                   derive-conflict?
                   save-learned-clauses?))
  (propagate! constraint-system))

(defmethod lookup-inconsistent? ((constraint-system itc-stn))
  "=> T or nil.
    Looks up the results of the last call to PROPAGATE!.
    Returns T iff the last call to PROPAGATE! determined that the
    set of constraints currently active in CONSTRAINT-SYSTEM is inconsistent.
    + CONSTRAINT-SYSTEM is an ITC-STN object, that is, an incremental
      consistency checker for a simple temporal network.
    Assumes that update-consistent! has been called since the last time
    state variable assignments have been changed."

  ;; To be paranoid during debugging, check whether propagation is complete.
  ;; Propagation should only be incomplete if a conflict was found.
  (unless (propagation-up-to-date? constraint-system)

    (warn "For ~a: incorrectly calling lookup-inconsistent? when propagation required.  Propagating now."
          constraint-system)
    (propagate! constraint-system))

  ;; Returns True IFF inconsistent.
  (stn-ub-inconsistent? constraint-system))

;;; Check:
;;; o Checked - Peng Yu implemented return-negative-cycle?, and says that it is no longer required.
;;;   Confirm how negative-cycle extraction is now performed,
;;;   and remove Return-negative-cycle? or redesign.
;;;   - Action item for Peng Yu.
;;;   We still need it for ITC, since its default conflict representtion are list of interval constraints, not edges.
;;;   This is not necessary for ITC-v2.
(defmethod extract-conflict ((constraint-system itc-stn) &key (return-negative-cycle? nil) &allow-other-keys)

  "=> (list Simple-Temporal-Constraint) or (list (list Simple-Temporal-Constraint)(list D-Edges)).
   Returns a subset of the active constraints (and optionally D-edges) of constraint-system
   that PROPAGATE! has determined to be mutually inconsistent.
   + CONSTRAINT-SYSTEM is an ITC-STN object that PROPAGATE!
     has determined to be inconsistent for the current assignment.
   If RETURN-NEGATIVE-CYCLE? is T,
   Then returns (list CONFLICTING-CONSTRAINTS CONFLICTING-D-EDGES)
   Else returns CONFLICTING-CONSTRAINTS.
   where CONFLICTING-D-EDGES is a list of distance-edges that form a negative cycle,
   and CONFLICTING-CONSTRAINTS is the set of inconsistent simple-temporal-constraints,
   corresponding to this negative cycle."

  ;; To be paranoid during debugging, check whether propagation is complete.
  (unless (propagation-up-to-date? constraint-system)
    (warn "For ~a: incorrectly calling extract-conflict when propagation required.  Propagating now."
          constraint-system)
    (propagate! constraint-system))

  (let* ((conflicting-d-edges (stn-ub-conflict constraint-system))
         (conflicting-constraints (itc-conflict-constraints conflicting-d-edges)))
    (if return-negative-cycle?
        (list conflicting-constraints conflicting-d-edges)
        conflicting-constraints)))

(defun propagation-up-to-date? (stn)
  "=> T or nil.
   Returns T iff no further propagation is currently required,
   to compute correct tightest interval bounds for SLN.
   + SLN is a simple-linear-network."

  (or (stn-queue-empty? stn)
      (stn-ub-inconsistent? stn)))
