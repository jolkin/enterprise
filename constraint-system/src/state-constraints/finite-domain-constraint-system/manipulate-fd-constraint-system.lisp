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

(defmethod get-assignment
    ((constraint-system state-constraint-system) variable-name value &rest initargs)

  " => sv-assignment object.
    Returns a state-variable assignment object for (= VARIABLE-NAME VALUE) in
    CONSTRAINT-SYSTEM.
    See defgeneric for details."

  (with-slots (state-space) constraint-system
    (apply #' get-assignment state-space variable-name value initargs)))

(defmethod assign! ((constraint-system state-constraint-system) variable-name value
                    &optional (truth-value +true+) (source nil))

  "=> T or nil.
   Makes assignment (= VARIABLE-NAME VALUE) have TRUTH-VALUE in SS
   based on SOURCE.  Issues error when invalid assertion.
   Return T when successful.
   See defgeneric for details."

  (with-slots (state-space) constraint-system
    (assign! state-space variable-name value truth-value source)))

(defmethod unassign! ((constraint-system state-constraint-system) variable-name value
                      &optional (truth-value +true+) (source nil))

  "Removes TRUTH-VALUE for assignment (= VARIABLE-NAME VALUE) in SS,
   based on SOURCE.  Issues error when invalid assertion.
   Return T when successful.
   See defgeneric for details."

  (with-slots (state-space) constraint-system
    (unassign! state-space variable-name value truth-value source)))
