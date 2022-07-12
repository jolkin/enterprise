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

;;;   ***
;;;   *** State-Space Constants
;;;   ***

(defconstant +cs-essential-state-space+ 'cs-essential-state-space
  "The most basic state-space class for state-constraint-system.")

(defconstant +cs-essential-variable-class+ 'cs-essential-variable
  "Parent class for ALL cs variables.")

(defconstant +cs-essential-proposition-class+ 'cs-essential-proposition
  "Parent class for ALL cs propositions.")

(defconstant +cs-state-space+ 'cs-state-space
  "Class used to implement finite domain variable constraint systems.")

(defconstant +cs-finite-domain-variable-class+ 'cs-finite-domain-variable
  "Parent class for ALL cs finite-domain variables.")

(defconstant +cs-assignment-class+ 'cs-assignment
  "Parent class for ALL cs variable assignments.")
