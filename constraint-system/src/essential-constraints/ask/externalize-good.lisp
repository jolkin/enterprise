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
;;;          Interface Function: Externalize-Good
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;;; To Do:
;;; o Need a consistent way of identifying base constraints,
;;;   and for  specifying whether or not they should be
;;;   included in a GOOD.

(defgeneric externalize-good (constraint-system good
                              &key &allow-other-keys)
  (:documentation
   "=> (list externalized-elements)
   Maps elements of GOOD of CONSTRAINT-SYSTEM from internal to external form.
   To accomplish this, applies EXTERNALIZE-GOOD-ELEMENT to each element
   of good to get its equivalent externalized elements, and
   returns a set of these externalized elements.

   Removes from the externalized set, elements denoting +TRUE+,
   and equivalent elements. Element equivalence is determined
   using EQUIVALENT-EXTERNAL-GOOD-ELEMENTS.

   + CONSTRAINT-SYSTEM is an ESSENTIAL-CONSTRAINT-SYSTEM object.

   + GOOD is a list of constraint objects of CONSTRAINT-SYSTEM.

  The externalized GOOD is tailored by methods:
   + EXTERNALIZE-GOOD-ELEMENT, which returns
     a list of elements representing the externalization
     of a constraint object, or +true+.

   + EQUIVALENT-EXTERNAL-GOOD-ELEMENTS, which returns true iff
     two externalized elements are equivalent."))

(defmethod externalize-good ((constraint-system essential-constraint-system) good
                             &key
                               &allow-other-keys)

  "=> (list externalized-elements)
   Implements EXTERNALIZE-GOOD for ESSENTIAL-CONSTRAINT-SYSTEM.

   See defgeneric for details."

  (flet ((equivalent-good-elements? (e1 e2)
           (equivalent-external-good-elements constraint-system e1 e2)))

    (loop for element in good
       for externalized-element = (externalize-good-element constraint-system element)
       unless (eql externalized-element +true+)
       appending externalized-element into external-good
       finally (return (values (remove-duplicates external-good
                                                  :test #'equivalent-good-elements?))))))

(defgeneric externalize-good-element (constraint-system good-element)
  (:documentation
   "=> List
    Maps GOOD-ELEMENT of CONSTRAINT-SYSTEM from internal to external form.
    If GOOD-ELEMENT is a tautology, then its external form is +TRUE+.
    Otherwise, its external form is a list, typically, of externalized assignments
    or constraints.

   + CONSTRAINT-SYSTEM is an ESSENTIAL-CONSTRAINT-SYSTEM object.

   + GOOD-ELEMENT is an element of a good of CONSTRAINT-SYSTEM,
     typically a constraint object."))

(defmethod externalize-good-element ((constraint-system essential-constraint-system)
                                     good-element)
  "=> List
    Maps GOOD-ELEMENT of CONSTRAINT-SYSTEM from internal to external form.
    If GOOD-ELEMENT is a tautology, then its external form is +TRUE+.
    Otherwise, its external form is a list, typically, of externalized assignments
    or constraints.
    See documentation string associated with defgeneric."

  (if (eql good-element +true+)
      (values +true+)
      (values (list good-element))))

(defgeneric equivalent-external-good-elements
    (constraint-system external-constraint1 external-constraint2)
  (:documentation
   "=> T or Nil
   Returns T iff EXTERNAL-CONSTRAINT1 and EXTERNAL-CONSTRAINT2
   denote the same constraint in CONSTRAINT-SYSTEM.

   + CONSTRAINT-SYSTEM is an ESSENTIAL-CONSTRAINT-SYSTEM object.

   + EXTERNAL-CONSTRAINT1, EXTERNAL-CONSTRAINT1 are external forms
     of constraint objects of CONSTRAINT-SYSTEM."))

(defmethod equivalent-external-good-elements
    ((constraint-system essential-constraint-system)
     external-constraint1 external-constraint2)
  "=> T or Nil
   Returns T iff EXTERNAL-CONSTRAINT1 and EXTERNAL-CONSTRAINT2
   denote the same constraint in CONSTRAINT-SYSTEM.
   See documentation string associated with defgeneric."
  (values (eql external-constraint1 external-constraint2)))
