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

;;; FIX:
;;; o Do we need to specify that the remaining arguments are &key?
(defmethod new-variable ((constraint-system essential-state-constraint-system)
                         &rest variable-description
                         &key &allow-other-keys)

  "=> variable object.
   Creates a new variable for STATE-SPACE,
   which is described by VARIABLE-DESCRIPTION,
   and whose source is SOURCE.
   See defgeneric for details."

  (with-slots (state-space) constraint-system
    (apply 'new-variable
           state-space
           variable-description)))

(defmethod get-variable
    ((constraint-system essential-state-constraint-system) variable-name &rest initargs)

  " => sv-assignment object.
    Returns a state-variable object for VARIABLE-NAME in
    CONSTRAINT-SYSTEM.
    See defgeneric for details."

  (with-slots (state-space) constraint-system
    (apply #' get-variable state-space variable-name initargs)))
