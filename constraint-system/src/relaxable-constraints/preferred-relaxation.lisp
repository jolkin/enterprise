;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   3)           Preferred-Relaxation-of-Constraints
;;;
;;;   Returns the most preferred maximal relaxation.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric preferred-relaxation-of-constraints
    (constraint-system ordered-constraints &key method)
  (:documentation "
                   + ORDERED-CONSTRAINTS is a list of mutually inconsistent constraint objects,
                     where the list denotes a total preference order,
                     from most to least preferred.

                   + METHOD is the method used to extract the conflict.
                      :rePlayXplain - The method presented on slide 93,
                         of `Computing Explanations in Problem Solving,'
                         Sullivan and Junker IJCAI09 Tutorial.

                  Returns the maximal relaxation of ORDERED-CONSTRAINTS
                  that is lexicographically most preferred amongst all
                  maximal relaxations, that is, maximizes the selection of
                  more preferred constraints."))

;;; To Do:
;;; o Modify to handle a base set of constraints.
;;;   All constraints within the base must appear in the returned relaxation.
(defmethod preferred-relaxation-of-constraints
    ((constraint-system relaxable-constraint-system)
     ordered-constraints &key (method :PreferredRelax))

  "Let ORDERED-CONSTRAINTS be a list of mutually inconsistent constraint objects,
       where the list denotes a total preference order,
       from most to least preferred.

   Method is the method used to extract the conflict.
        :rePlayXplain - The method presented on slide 93,
           of `Computing Explanations in Problem Solving,'
            Sullivan and Junker IJCAI09 Tutorial.

   Returns the maximal relaxation of ORDERED-CONSTRAINTS
           that is lexicographically most preferred amongst all
           maximal relaxations, that is, maximizes the selection of
           more preferred constraints."

  (case method

    (:PreferredRelax
     (PreferredRelax constraint-system ordered-constraints))

    (otherwise
     (error "Method ~a for preferred-relaxation-of-constraints is not supported.
           for constraint-system ~a and constraints ~a."
            method constraint-system ordered-constraints))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                PreferredRelax
;;;
;;;   Returns the most preferred maximal relaxation.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric PreferredRelax
    (constraint-system ordered-constraints)
  (:documentation
   "Let ORDERED-CONSTRAINTS be a list of mutually inconsistent constraint objects,
       where the list denotes a total preference order,
       from most to least preferred.

   Returns the maximal relaxation of ORDERED-CONSTRAINTS
           that is lexicographically most preferred amongst all
           maximal relaxations, that is, maximizes the selection of
           more preferred constraints."))

;;; From Slide 93 of "Computing Explanations in Problem Solving,"
;;; Sullivan and Junker IJCAI09 Tutorial.

;;; To Do:
;;; o Check that this is a correct interpretation.
;;; o Modify to handle a base set of constraints.
;;;   All constraints within the base must appear in the returned relaxation.
(defmethod PreferredRelax
    ((constraint-system relaxable-constraint-system)
     Ordered-Constraints)

  "Let ORDERED-CONSTRAINTS be a list of mutually inconsistent constraint objects,
       where the list denotes a total preference order,
       from most to least preferred.

   Returns the maximal relaxation of ORDERED-CONSTRAINTS
           that is lexicographically most preferred amongst all
           maximal relaxations, that is, maximizes the selection of
           more preferred constraints."

  ;; Add each constraint of ORDERED-CONSTRAINTS, to the relaxation.
  ;; Keep if consistent, else remove.
  (loop with reversed-preferred-relaxation = '()
     for c in ordered-constraints
     do (push c reversed-preferred-relaxation)
     unless (consistent-constraints? constraint-system reversed-preferred-relaxation)
     do (pop reversed-preferred-relaxation)
     finally (return (nreverse reversed-preferred-relaxation))))
