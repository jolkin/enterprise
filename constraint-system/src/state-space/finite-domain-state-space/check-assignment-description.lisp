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

;;; To Do:
;;; o Check if we need a separate method for checking truth assignments.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;     Check Correctness of Assignment Description
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric check-cs-assignment-description?
    (state-space assignment-description
     &key allow-objects? &allow-other-keys)

  (:documentation

   "=> T or NIL.
   Checks that ASSIGNMENT-DESCRIPTION (= variable-name value)
   describes a valid assignment to a defined cs finite-domain variable of
   STATE-SPACE.  Returns T if valid, otherwise nil.
   + If ALLOW-OBJECTS?, then the assignment or variable may be an object.
   + STATE-SPACE is a state-space object containing the variable being assigned.
   + <ASSIGNMENT-DESCRIPTION> :=
       (= <VARIABLE-DESCRIPTION> <VALUE>) | <CS-ASSIGNMENT-OBJECT>
     <VARIABLE-DESCRIPTION> := <VARIABLE-NAME> | <VARIABLE-OBJECT>
        of a variable defined in STATE-SPACE.
     <VALUE> := domain element of variable associated with  <VARIABLE-DESCRIPTION>.
   + Warns if assignment is invalid."))

(defmethod check-cs-assignment-description?
    ((state-space cs-state-space) assignment-description
     &key allow-objects? &allow-other-keys)

  "=> T or NIL.
   Checks that ASSIGNMENT-DESCRIPTION (= variable-name value) describes
   a valid assignment to a defined variable of STATE-SPACE.
   See documentation string associated with defgeneric."

  (cond ((typep assignment-description +cs-assignment-class+)

         ;; Its a cs-assignment object.
         (cond (allow-objects?

                ;; Confirm that cs-assignment is of the type declared for state-space.
                (values
                 (correct-cs-assignment-type? state-space assignment-description)))

               (:otherwise
                (warn "Assignment object ~a provided in place of assignment description."
                      assignment-description)
                (values nil))))

        ((assignment-expression? assignment-description)

         ;; Its a (= variable value) expression.
         (let ((variable-name (assignment-variable assignment-description)))

           (cond ((and (not allow-objects?)
                       (correct-cs-variable-type? state-space variable-name))

                  (warn "Variable object ~a provided in place of a variable-name in ~a."
                        variable-name assignment-description)

                  (values nil))

                 (:otherwise

                  (let ((variable (if (correct-cs-variable-type? state-space variable-name)
                                      variable-name
                                      (find-cs-ss-variable state-space variable-name))))

                    (if (null variable)

                        (progn
                          (warn "Variable-name ~A, appearing in assignment ~A, is not ~
                                   a defined variable for state-space ~A."
                                (assignment-variable assignment-description)
                                assignment-description state-space)

                          (values nil))

                        (let ((value (assignment-value assignment-description)))
                          (cond ((value-in-domain? variable value)
                                 (values T))

                                (:otherwise
                                 (warn "Value ~A, appearing in assignment ~A, ~
                                          is not in the domain of ~
                                          variable ~A for state-space ~A."
                                       value assignment-description
                                       variable state-space)

                                 (values nil))))))))))

        (:otherwise

         ;; Does not denote an assignment expression.
         (values nil))))
