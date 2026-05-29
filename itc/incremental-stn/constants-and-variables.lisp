;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)

;;; ***********************************************************************
;;;
;;;                Constants
;;;
;;; ***********************************************************************

(eval-when (:compile-toplevel :load-toplevel :execute)

    (defconstant +unknown+ nil)

;;; Each node now has a status of {unreached, labeled, scanned}.
;;; It is a variation of the label correcting operations.
;;; - Added by Andrew Yi Huang.

  (defconstant +unreached+ 'unreached
    "The bound of event has not yet been tightened through propagation.")

  (defconstant +labeled+ 'labeled
    "A bound for event has been computed through edge relaxation, and the
     edge used has been recorded as support for that event bound.
     It has not yet been checked for a negative loop or propagated.")

  (defconstant +scanned+ 'scanned
    "A bound has been computed for event, propagated and checked for
     consistency."))


;;; ***********************************************************************
;;;
;;;                Variables
;;;
;;; ***********************************************************************

;;; Variables To Track Performance.

(defvar *ITC-statistics-p* nil
  "Controls whether or not ITC collects performance
   statistics.  Statistics are only collected if the
   variable is non-NIL.")

(defvar *propagate-counter* 0

  "Number of times PROPAGATE is called.")

(defvar *remove-constraint-counter* 0
  "Number of times REMOVE-CONSTRAINT is called.")

;;; To Do:
;;; o Determine which counters are required for maintaining statistics,
;;;   and writing the statistics functions for the test suite.

;;; (defvar *tighten-bound-counter* 0
;;;  "Number of times ASSIGN-TRUTH-VALUE is called.")

;;; (defvar *unassign-truth-value-counter* 0
;;;  "Number of times UNASSIGN-TRUTH-VALUE is called.")

;;; (defvar *update-proposition-clause-counter* 0
;;;  "Number of times UPDATE-PROPAGATION-CLAUSE is called.")

;;; (defvar *update-clause-for-unassigned-proposition-counter* 0
;;;  "Number of times UPDATE-CLAUSE-FOR-UNASSIGNED-PROPOSITION is called.")
