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

;; Fix:
;;  o Can we eliminate conditional-mixed-constraint-system?
;;    - We don't appear to have methods or slots specific to it.
;;    - Confirm and delete.

;; To Do:
;; o Make sure that a constraint's record of guard activation is updated properly.  Determine who uses the
;;   record, and check that its used properly.

;; Note: Mixed needs to go to the left of conditional-constraint-system, in order to over-ride the
;; behavior implemented for conditional-constraint-system, acting as a component.
(defclass conditional-mixed-constraint-system (mixed-state-constraint-system conditional-constraint-system)

  ()

  (:documentation "A mixed conditional constraint-system object that performs
                   incremental identification of active variables and constraints
                   over a mixture of constraint systems, coupled through shared
                   conditional variables."))
