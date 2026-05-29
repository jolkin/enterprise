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

(defgeneric internalize-cs-assignment-description
    (state-space description)

  (:documentation

   "=> CS-ASSIGNMENT object or NIL.
   When DESCRIPTION denotes an assignment (= variable value)
   to a variable in STATE-SPACE, returns the corresponding
   assignment object.

   + DESCRIPTION
        := (= <variable-name> <value>) | <assignment-object>
     <assignment-object> :=  a valid instance of CS-ASSIGNMENT,
        for a defined variable in STATE-SPACE.
     <variable-name> := variable name or instance of a variable
        defined in STATE-SPACE.
     <value> := element of variable's domain.

   + Returns NIL if not an assignment description.

   + If DESCRIPTION denotes an assignment, then assumes it is
     a valid assignment to a variable in state-space.

   + Use CHECK-CS-ASSIGNMENT-DESCRIPTION? to check the validity
     of the assignment-description, before calling."))

(defmethod internalize-cs-assignment-description
    ((state-space cs-state-space) description)

  "=> CS-ASSIGNMENT object or NIL.
   When DESCRIPTION denotes an assignment (= variable value)
   to a variable in STATE-SPACE, returns the corresponding
   assignment object.

   Assumes DESCRIPTION is valid.  Use CHECK-CS-ASSIGNMENT-DESCRIPTION?
   to confirm validity if needed.

   See documentation string associated with defgeneric."

  (cond ((typep description +cs-assignment-class+)

         (values description))

        ((assignment-expression? description)

         ;; Its a (= variable value) expression.
         (let* ((variable-or-name (assignment-variable description))
                ;; Variable of assignment might be a name or variable object,
                ;; convert to a name.
                (variable-name (if (correct-cs-variable-type? state-space variable-or-name)
                                   (cs-variable-name variable-or-name)
                                   variable-or-name))
                (assignment-value (assignment-value description))
                (assignment-object (find-cs-ss-assignment
                                    state-space variable-name assignment-value)))
           (values assignment-object)))

        (:otherwise

         ;; Does not denote an assignment expression.
         (values nil))))
