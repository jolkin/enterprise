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
;;;                Propositional Constraint System Objects
;;;
;;; ***********************************************************************

;;;   Extends a constraint system to propositional logic constraints,
;;;   and invokes incremental updates as truth assignments are modified.

;;;   A propositional constraint system <V,C> is a set of
;;;   - propositional variables P with domain {True, False}, and
;;;   - clausal constraints C over subsets of P.

;;;   A clausal constraint <P',C> is comprised of
;;;   - scope P' subset P,
;;;   - clause C P -> {True, False}.
;;;     ::= l1 or l2 ... l2
;;;     where l := p | not p, such that  p in P'

(defclass propositional-constraint-system (essential-state-constraint-system)

  ((state-space-type :initform +propositional-state-space-class+)
   (default-constraint-type-name :initform +propositional-constraint-class+))

  (:documentation "A propositional constraint-system object.
                   Consists of logical constraints over
                   propositional variables.

                   Important: For subclasses, must define constraint-type-class
                   and variable-type-class methods to specify supported
                   constraint and variable types."))
