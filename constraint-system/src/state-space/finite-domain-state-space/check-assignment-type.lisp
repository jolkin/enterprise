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

(defgeneric correct-cs-assignment-type?
    (state-space assignment)

  (:documentation
   "=> T or NIL.
   Checks that ASSIGNMENT and its VARIABLE match
   their declared types in STATE SPACE.
   + STATE-SPACE is a cs-state-space object.
   + ASSIGNMENT is a cs-assignment object"))

(defmethod correct-cs-assignment-type?
    ((state-space cs-state-space) (assignment cs-assignment))

  "=> T or NIL.
   Checks that ASSIGNMENT and its VARIABLE match
   their declared types in STATE SPACE.

   See documentation string associated with defgeneric."

  ;; Confirm that assignment is of the type
  (with-slots (variable) assignment
    (if (typep variable +cs-essential-variable-class+)
        (with-slots (assignment-type) variable
          (if (typep assignment
                     assignment-type)
              (values T)
              (values nil)))
        (values nil))))
