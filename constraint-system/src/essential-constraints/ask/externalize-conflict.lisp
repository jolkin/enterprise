;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Interface Function: Externalize-Conflict
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;;; To Do:
;;; o Need a consistent way of identifying base constraints, and for
;;;   specifying whether or not they should be included in a conflict.

(defgeneric externalize-conflict (constraint-system conflict
                                  &key &allow-other-keys)
  (:documentation
   "=> (list externalized-elements)
   Maps elements of CONFLICT of CONSTRAINT-SYSTEM from internal to external form.
   To accomplish this, APPLIES EXTERNALIZE-CONFLICT-ELEMENT to each element of
   conflict to get its equivalent externalized elements, and
   returns a list of these externalized elements.

   Removes from the externalize set, elements denoting +TRUE+, and duplicate elements.
   Element equivalence is determined using TEST.

   Typically, a conflict is internally represented as a
   set of inconsistent constraints.  External form is
   typically a combination of the assignments and constraints
   that are part of the constraint interface.  For example,
   external form might be a set of assignments that imply
   the conflicting constraints, or the subset of the conflicting
   constraints that are not base constraints.

   + CONSTRAINT-SYSTEM is an ESSENTIAL-CONSTRAINT-SYSTEM object.

   + CONFLICT is a list of constraint objects of CONSTRAINT-SYSTEM.

  The externalized conflict is tailored by methods:
   + EXTERNALIZE-CONFLICT-ELEMENT, which returns
     a list of elements representing the externalization
     of a constraint object, or +true+.

   + EQUIVALENT-EXTERNAL-CONFLICT-ELEMENTS which returns true iff
     two externalized elements are equivalent."))

(defmethod externalize-conflict ((constraint-system essential-constraint-system) conflict
                                 &key (return-original-conflict? nil)
                                   &allow-other-keys)

  "=> (list externalized-elements)
   Implements externalize-conflict for essential-constraint-system.
   See documentation string associated with defgeneric."

  (flet ((equivalent-conflict-elements? (e1 e2)
           (equivalent-external-conflict-elements constraint-system e1 e2)))

    (loop for element in conflict
       for externalized-element = (externalize-conflict-element constraint-system element
                                                                :return-original-conflict? return-original-conflict?)
       unless (eql externalized-element +true+)
       appending externalized-element into external-conflict
       finally (return (values (remove-duplicates external-conflict
                                                  :test #'equivalent-conflict-elements?))))))

(defgeneric externalize-conflict-element (constraint-system conflict-element
                                          &key
                                            &allow-other-keys)
  (:documentation
   "=> List
    Maps CONFLICT-ELEMENT of CONSTRAINT-SYSTEM from internal to external form.
    If CONFLICT-ELEMENT is a tautology, then its external form is +TRUE+.
    Otherwise, its external form is a list, typically, of externalized assignments
    or constraints.

   + CONSTRAINT-SYSTEM is an ESSENTIAL-CONSTRAINT-SYSTEM object.

   + CONFLICT-ELEMENT is an element of a conflict of CONSTRAINT-SYSTEM,
     typically a constraint object."))

(defmethod externalize-conflict-element ((constraint-system essential-constraint-system)
                                         conflict-element
                                         &key
                                           &allow-other-keys)
  "=> List
    Maps CONFLICT-ELEMENT of CONSTRAINT-SYSTEM from internal to external form.
    If CONFLICT-ELEMENT is a tautology, then its external form is +TRUE+.
    Otherwise, its external form is a list, typically, of externalized assignments
    or constraints.
    See documentation string associated with defgeneric."

  (if (eql conflict-element +true+)
      (values +true+)
      (values (list conflict-element))))

(defgeneric equivalent-external-conflict-elements (constraint-system external-element1 external-element2)
  (:documentation
   "=> T or Nil
   Returns T iff EXTERNAL-ELEMENT1 and EXTERNAL-ELEMENT2
   denote the same constraint in CONSTRAINT-SYSTEM.

   + CONSTRAINT-SYSTEM is an ESSENTIAL-CONSTRAINT-SYSTEM object.

   + EXTERNAL-ELEMENT1, EXTERNAL-ELEMENT1 are external forms
     of constraint objects of CONSTRAINT-SYSTEM."))

(defmethod equivalent-external-conflict-elements ((constraint-system essential-constraint-system)
                                                  external-element1 external-element2)
  "=> T or Nil
   Returns T iff EXTERNAL-ELEMENT1 and EXTERNAL-ELEMENT2
   denote the same constraint in CONSTRAINT-SYSTEM.
   See documentation string associated with defgeneric."
  (values (eql external-element1 external-element2)))
