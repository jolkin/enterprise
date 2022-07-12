;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2016 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;; This file contains procedures for setting and querying the current
;;; candidate, and changing the assertion of current candidate in Constraint System.

;;; Module Interface Function
;;; o clear-current-candidate-from-constraints!
;;; o switch-previous-to-current-candidate-in-constraints

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; To Do
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Optimization:
;;; o If previous and current are the same, should we still make a switch?

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Module Interface Functions
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric clear-current-candidate-from-constraints! (constraint-system)

  (:documentation
   "=> Called for effect.
    Clears the current candidate of CONSTRAINT-SYSTEM
    and removes the assertion of the current candidate
    within CONSTRAINT-SYSTEM.
    + CONSTRAINT-SYSTEM is an essential-state-constraint-system object. "))

(defmethod clear-current-candidate-from-constraints!
    ((constraint-system essential-state-constraint-system))

  "=> Called for effect.
    Clears the current candidate of CONSTRAINT-SYSTEM
    and removes the assertion of the current candidate
    within CONSTRAINT-SYSTEM.
    see defgeneric."

  (let ((candidate-state (candidate-state constraint-system)))

    ;; Note: VAR and STATE reference cangen variables and state assignments.
    (flet ((remove-assignment! (var state)
             (declare (ignore var))
             (unless (equal (variable-state-current-assignment state) :unassigned)

               (unassert! constraint-system
                          (variable-state-current-assignment state)
                          +true+
                          :current-candidate) ;the source
               (setf (variable-state-current-assignment state) :unassigned))
             (setf (variable-state-previous-assignment state) :unassigned)))

      (declare (dynamic-extent #'remove-assignment!))
      (maphash #'remove-assignment! candidate-state))

    T))

;;; Optimization:
;;; o If previous and current are the same, should we still make a switch?
(defgeneric switch-previous-to-current-candidate-in-constraints
    (constraint-system)
  (:documentation
   "=> Called for effect.
    Given a CONSTRAINT-SYSTEM in which the previous candidate
    has been asserted into its constraint-system,
    update CONSTRAINT-SYSTEM so that its
    asserted assignments are only those specified in the
    current candidate.
    + CONSTRAINT-SYSTEM is an essential-state-constraint-system object.
    + current and previous assignments are state-assignment
      objects of CONSTRAINT-SYSTEM."))

(defmethod switch-previous-to-current-candidate-in-constraints
    ((constraint-system essential-state-constraint-system))

  "=> Called for effect.
   Given a CONSTRAINT-SYSTEM in which the previous candidate
   has been asserted into CONSTRAINT-SYSTEM,
   update CONSTRAINT-SYSTEM so that its
   asserted assignments are only those specified in the
   current candidate.
   See defgeneric."

  ;;  (when *bfs-debug*
  ;;    (format t "~%  Changing from previous to current search state:"))
  ;;  (format t "******************************~%")

  ;; Note: VAR and CANDIDATE-STATE reference constraint-system variables and assignments.
  (let ((candidate-state (candidate-state constraint-system)))

    (flet ((switch-assignment-for-variable (var state)
             (declare (ignore var))
             (let ((current (variable-state-current-assignment state))
                   (previous (variable-state-previous-assignment state)))

               (unless (eql previous current)
                 (unless (equal previous :unassigned)
                   (unassert! constraint-system
                              previous
                              +true+
                              :CURRENT-CANDIDATE)) ; Source
                 (unless (equal current :unassigned)
                   (assert! constraint-system
                            current
                            +true+
                            :CURRENT-CANDIDATE)))))); Source

      (declare (dynamic-extent #'switch-assignment-for-variable))

      (maphash #'switch-assignment-for-variable candidate-state))))
