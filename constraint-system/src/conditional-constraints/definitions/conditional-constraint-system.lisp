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
;;;                Conditional Constraint System Objects
;;;
;;; ***********************************************************************

;;;   Extends a constraint system to a conditional constraint system,
;;;   and incrementally updates constraint activation as variable
;;;   assignments are modified.

;;;   A conditional constraint system <V,V',C> is a set of
;;;   - state variables V with corresponding domain D,
;;;   - conditional variables V' with finite domain D', and
;;;   - conditional constraints C over subsets of V and V'.

;;;   A conditional constraint <S,S',G,R> is comprised of
;;;   - scopes S subset V and S' subset V',
;;;   - guard G: S' -> {True, False}, and
;;;   - relation R: S -> {True, False}.

;;;   A guard is express as a list of assignments to S'.

;;; Acronyms:
;;; o conditional-constraint-system (CCS)
;;; o conditional-variable (CV)

;;; To Do:

;;; o Merge constraint-system variable classes
;;;   with candidate generator variable classes.
;;;   - For subclass conditional-constraint-system,
;;;     unify guarded variables.

(defclass conditional-constraint-system (state-constraint-system)

  ((default-constraint-type-name :initform +conditional-constraint-class+)
   (state-space-type :initform +conditional-state-space-class+))

  (:documentation
   "A conditional constraint-system object that performs
    incremental identification of active variables and constraints."))
