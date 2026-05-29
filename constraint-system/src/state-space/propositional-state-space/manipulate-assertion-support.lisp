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

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;             Triggers Supporting Assert! and Unassert!
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Processing the Effects of Adding Assignments
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric added-true! (proposition &key support &allow-other-keys)
  (:documentation
   "=> Called for effect.
    Processes the effects of proposition changing from unassigned to True.
    + PROPOSITION is a state-space essential-proposition object."))

(defgeneric added-false! (proposition &key support &allow-other-keys)
  (:documentation
   "=> Called for effect.
    Processes the effects of proposition changing from unassigned to False.
    + PROPOSITION is a state-space essential-proposition object."))


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Processing the Effects of Removing Assertion
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric removed-true! (proposition &key support &allow-other-keys)
  (:documentation
   "=> Called for effect.
    Processes the effects of proposition changing from True to unassigned.
    + PROPOSITION is a state-space essential-proposition object."))

(defgeneric removed-false! (proposition &key support &allow-other-keys)
  (:documentation
   "=> Called for effect.
    Processes the effects of proposition changing from False to unassigned.
    + PROPOSITION is a state-space essential-proposition object."))


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Place Holder Implementations
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod added-true! ((proposition cs-essential-proposition) &key &allow-other-keys)

  "=> Called for effect.
  Processes the effects of proposition changing from unassigned to TRUE.
  See documentation associated with generic function."

  (error "Added-true! not supported for proposition ~a of type ~a."
         proposition (type-of proposition)))

(defmethod added-false! ((proposition cs-essential-proposition) &key &allow-other-keys)

  "=> Called for effect.
  Processes the effects of proposition changing from unassigned to False.
  See documentation associated with generic function."

  (error "Added-false! not supported for proposition ~a of type ~a."
         proposition (type-of proposition)))

(defmethod removed-true! ((proposition cs-essential-proposition) &key &allow-other-keys)

  "=> Called for effect.
  Processes the effects of proposition changing from TRUE to unassigned.
  See documentation associated with generic function."

  (error "Removed-true! not supported for proposition ~a of type ~a."
         proposition (type-of proposition)))

(defmethod removed-false! ((proposition cs-essential-proposition) &key &allow-other-keys)

  "=> Called for effect.
  Processes the effects of proposition changing from False to unassigned.
  See documentation associated with generic function."

  (error "Removed-false! not supported for proposition ~a of type ~a."
         proposition (type-of proposition)))
