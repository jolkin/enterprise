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
;;;                State Constraint System Objects
;;;
;;; ***********************************************************************

;;;   Extends a constraint system to a finite state constraint system,
;;;   and invokes incremental updates as variable assignments are modified.

;;;   A state constraint system <V,C> is a set of
;;;   - state variables V with corresponding domain D, and
;;;   - state constraints C over subsets of V.

;;;   A state constraint <S,R> is comprised of
;;;   - scopes S subset V,
;;;   - relation R: S -> {True, False}.

;;; Acronyms:
;;; o state-constraint-system (SCS)
;;; o state-variable (SV)

;;; Fix:
;;; o For default-constraint-type-name
;;;   - Decide if a type can be given here, instead of a type name.
;;;     This makes simple use easier.

;;; o state-constraint-system -> finite-domain-constraint-system
;;;   cs-state-space -> cs-finite-domain-state-space
;;;   state-constraint -> finite-domain-constraint  (?).
(defclass state-constraint-system (propositional-constraint-system)

  ((state-space-type :initform +cs-state-space+)
   (default-constraint-type-name :initform +state-constraint+))

  (:documentation "A finite domain, state constraint-system object.
                   Consists of constraints over (in part)
                   finite domain state variables.

                   Important: For subclasses, must define constraint-type-class
                   and variable-type-class methods to specify supported
                   constraint and variable types."))
