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

(defmethod new-proposition
    ((constraint-system propositional-constraint-system) &rest initargs)

  "=> cs-essential-proposition object.
   Returns a proposition object for DESCRIPTION in CONSTRAINT-SYSTEM.
   See defgeneric for details."

  (with-slots (state-space) constraint-system
    (apply #' new-proposition state-space initargs)))

(defmethod get-proposition
    ((constraint-system propositional-constraint-system) description &rest initargs)

  "=> cs-essential-proposition object.
   Returns a proposition object for DESCRIPTION in CONSTRAINT-SYSTEM.
   See defgeneric for details."

  (with-slots (state-space) constraint-system
    (apply #'get-proposition state-space description initargs)))

(defmethod assert! ((constraint-system propositional-constraint-system)
                    (proposition cs-essential-proposition)
                    &optional (truth-value +true+) (source nil))

  "=> Called for effect.
   Adds assertion that ASSIGNMENT is TRUTH-VALUE in CONSTRAINT-SYSTEM,
   based on SOURCE.
   + CONSTRAINT-SYSTEM is a state-constraint-system object.
   See documentation string associated with generic function."

  (with-slots (state-space) constraint-system
    (assert! state-space proposition truth-value source)))

(defmethod unassert! ((constraint-system propositional-constraint-system)
                      (proposition cs-essential-proposition)
                      &optional (truth-value +true+) (source nil))

  "=> Called for effect.
   Remove TRUTH-VALUE for ASSIGNMENT from CONSTRAINT-SYSTEM,
   based on SOURCE.
   + CONSTRAINT-SYSTEM is a state-constraint-system object.
   See documentation string associate with generic function."

  (with-slots (state-space) constraint-system
    (unassert! state-space proposition truth-value source)))
