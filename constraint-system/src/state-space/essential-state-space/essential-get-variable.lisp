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
;;;   Retrieving Variable Objects
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric get-variable (constraint-system-or-state-space variable-name
                          &key check? &allow-other-keys)
  (:documentation "=> variable object.
                   Returns a variable object for VARIABLE-NAME
                   in CONSTRAINT-SYSTEM-OR-STATE-SPACE.
                   + CONSTRAINT-SYSTEM-OR-STATE-SPACE is either a STATE-CONSTRAINT-SYSTEM
                     or a CS-STATE-SPACE object.
                   + VARIABLE-NAME must be the name OR object instance of a
                     defined variable of STATE-SPACE. or its CONSTRAINT-SYSTEM.
                   + CHECK?, if TRUE, then checks that VARIABLE-NAME
                     is a valid variable defined in STATE-SPACE.
                     If not, issues an error.  Defaults to T."))


(defmethod get-variable
    ((SS cs-essential-state-space) variable-name &key (check? 'T) (warn? 'T) &allow-other-keys)

  " => cs-variable object.
    Returns a cs-variable object for VARIABLE-NAME in SS.
    See defgeneric for details."

  ;; Note: All assignments for VARIABLE-NAME are created when the
  ;;       variable is defined, hence we never need to create the
  ;;       assignment during a call to GET.

  (when (typep variable-name +cs-essential-variable-class+)
    ;; Variable instance received, extract its name.
    (setq variable-name (cs-variable-name variable-name)))

  (let ((variable (find-cs-ss-variable SS variable-name)))

    (when (null variable)
      (if check?
          ;; If variable object doesn't exist for a valid assignment,
          ;; it must be a bug in state-space (shouldn't happen).
          (error "No variable object defined for variable named ~a in ~a."
                 variable-name SS)
          (when warn?
            ;; If the assignment object doesn't exist, then for cs-state-space
            ;; the assignment must be invalid.  Might as well warn.
            (warn "No variable named ~a defined in ~s.  Returning no variable object."
                  variable-name SS))))

      (values variable)))
