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

(defmethod get-proposition :around
    ((state-space cs-state-space) description
     &key &allow-other-keys)

  "=> cs-essential-proposition object.
   + DESCRIPTION :=
        (= <VARIABLE-NAME> <VALUE>) | CS-ASSIGNMENT-OBJECT | PROPOSITION-DESCRIPTION | CS-ESSENTIAL-PROPOSITION-OBJECT
     <VARIABLE-NAME> := name of defined state variable for STATE-SPACE
        | STATE-VARIABLE-OBJECT of STATE-SPACE.
      <VALUE> := element of the domain of <VARIABLE-NAME>.

    See defgeneric for details."

  ;; If it denotes a cs-assignment, internalize as a state assignment.
  ;; Otherwise, continue to next method, to internalize as a generic boolean proposition.


  (let ((cs-assignment (internalize-cs-assignment-description
                        state-space description)))
    (if (not (null cs-assignment))

        ;; Internalized as an assignment.
        (values cs-assignment)

        ;; Process as a regular proposition.
        (call-next-method))))
