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

;;; The Following functions support (IN)CONSISTENT-WITH?.

;;;   ***
;;;   *** Asserting and Removing Variable Assignments
;;;   ***

;;; Note: The following functions operate directly on assignment objects.
;;;       Assign! and unassign! are equivalent user functions that operate
;;;       on variable names and values.  They are user friendly, but less
;;        efficient.

;;;   ***
;;;   *** Asserting Sets of Variable Assignment Objects
;;;   ***

(defgeneric assert-assignments!
    (constraint-system source assignment-descriptions)
  (:documentation "=> Called for effect.
                   Asserts every assignment in ASSIGNMENT-DESCRIPTIONS.
                   + CONSTRAINT-SYSTEM is an essential-constraint-system object.
                   + SOURCE is an sexpression, indicating the source
                     of each assignment.
                   + Each ASSIGNMENT-DESCRIPTION is a list:
                       (VARIABLE-NAME VALUE &OPTIONAL (TRUTH-VALUE +TRUE+))
                     denoting assignment
                       (= VARIABLE-NAME VALUE)
                     having TRUTH-VALUE in CONSTRAINT-SYSTEM."))

(defmethod assert-assignments!
    ((constraint-system essential-constraint-system) source assignment-descriptions)

  "=> Called for effect.
   Asserts every assignment in ASSIGNMENT-DESCRIPTIONS.

   Currently, only supports TRUTH-VALUE of +true+.
   Invokes error, otherwise.

   See defgeneric for details."

  (loop for (variable-name value . truth-value-list)
     in assignment-descriptions
     ;; default truth-value to +true+
     for truth-value = (or (first truth-value-list) +true+)
     do (assign! constraint-system variable-name value truth-value source)))

;;;   ***
;;;   *** Removing Sets of Variable Assignment Objects
;;;   ***

(defgeneric unassert-assignments!
    (constraint-system source assignment-descriptions)
  (:documentation "=> Called for effect.
                   Unasserts every assignment in ASSIGNMENT-DESCRIPTIONS.
                   + CONSTRAINT-SYSTEM is a constraint-system object.
                   + SOURCE is an sexpression, indicating the source
                     of each assignment.
                   + Each ASSIGNMENT-DESCRIPTION is a list:
                       (VARIABLE-NAME VALUE &OPTIONAL (TRUTH-VALUE +TRUE+))
                     denoting assignment
                       (= VARIABLE-NAME VALUE)
                     having TRUTH-VALUE in CONSTRAINT-SYSTEM."))

(defmethod unassert-assignments!
    ((constraint-system essential-constraint-system) source assignment-descriptions)

  "=> Called for effect.
   Unasserts every assignment in ASSIGNMENT-DESCRIPTIONS.

   Currently, only supports TRUTH-VALUE of +true+.
   Invokes error, otherwise.

   See defgeneric for details."

  (loop for (variable-name value . truth-value-list)
     in assignment-descriptions
     ;; default truth-value to +true+
     for truth-value = (or (first truth-value-list) +true+)
     do (unassign! constraint-system variable-name value truth-value source)))


;;;   ***
;;;   *** User Interface to Assign or Unassign a Value to a Variable.
;;;   ***

(defgeneric assign!
    (constraint-system variable-name value &optional truth-value source)
  (:documentation  "=> T or nil.
                    Makes assignment (= VARIABLE-NAME VALUE)
                    have TRUTH-VALUE in CONSTRAINT-SYSTEM based on SOURCE.
                    + CONSTRAINT-SYSTEM is a constraint-system object.
                    + VARIABLE-NAME must be a defined variable in CONSTRAINT-SYSTEM.
                    + VALUE must be an element of the domain of VARIABLE-NAME.
                    + TRUTH-VALUE must be one of +TRUE+ or +FALSE+.

                    If these conditions are not satisfied, then an error is issued,
                    no assertion is made.

                    Returns T iff success."))

(defgeneric unassign!
    (constraint-system variable-name value &optional truth-value source)
  (:documentation  "=> T or nil
                    Removes TRUTH-VALUE for assignment (= VARIABLE-NAME VALUE)
                    in CONSTRAINT-SYSTEM based on SOURCE.
                    + CONSTRAINT-SYSTEM is a constraint-system object.
                    + VARIABLE-NAME must be a defined variable in CONSTRAINT-SYSTEM.
                    + VALUE must be an element of the domain of VARIABLE-NAME.
                    + TRUTH-VALUE must be one of +TRUE+ or +FALSE+.

                    If these conditions are not satisfied, then an error is issued,
                    no assertion is made.

                    Returns T iff success."))
