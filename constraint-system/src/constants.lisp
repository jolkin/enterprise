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
;;;                Constraint System Constants
;;;
;;; ***********************************************************************


;;; Essentials of a Constraint System

(defconstant +essential-constraint-system-class+ 'essential-constraint-system
  "Most basic class for implementing constraint systems.")

(defconstant +essential-constraint-class+ 'essential-constraint
  "Most basic class for implementing constraints.")


;;; Constraint System with Variables

;;; Fix:
;;; o * -> *-class
(defconstant +essential-state-constraint-system+ 'essential-state-constraint-system
  "Class used to implement all constraint systems involving variables that are
   created using new variable.")

(defconstant +essential-state-space-class+ 'cs-essential-state-space
  "Class used to implement all constraint systems state space")

(defconstant +essential-variable-class+ 'cs-essential-variable
  "Class used to implement all constraint system variables.")


;;; Constraint System with Propositional Variables

(defconstant +GIVEN+ :GIVEN "Support for a proposition, denoting a premise.")

;;; Fix:
;;; o * -> *-class
(defconstant +propositional-constraint-system+ 'propositional-constraint-system
  "Class used to implement all constraint systems involving variables that are
   created using new variable.")

(defconstant +propositional-state-space-class+ 'cs-propositional-state-space
  "Class used to implement state spaces with propositional variables.")

(defconstant +propositional-constraint-class+ 'propositional-constraint
  "Class used to implement constraints over propositional variables.")

(defconstant +essential-proposition-class+ 'cs-essential-proposition
  "Class used to implement all constraint system propositional variables.")


;;; Constraint System with Finite Domain Variables

;;; Fix:
;;; o * -> *-class
(defconstant +state-constraint-system+ 'state-constraint-system
  "Class used to implement finite domain variable constraint systems.")

;;; Fix:
;;; o * -> *-class
(defconstant +state-constraint+ 'state-constraint
  "Class used to implement constraints over finite domain variables.")


;;; Constraint System with Conditional Variables and Constraints

(defconstant +conditional-constraint-class+ 'conditional-constraint
  "Class for constraints that are activated by guard assignments.")

(defconstant +conditional-state-space-class+ 'conditional-state-space
  "Class for constraints that are activated by guard assignments.")

(defconstant +conditional-variable-class+ 'conditional-variable
  "Class used to implement conditional variables.")

(defconstant +conditional-variable-assignment-class+ 'cv-assignment
  "Class used to implement assignments to conditional variables.")
