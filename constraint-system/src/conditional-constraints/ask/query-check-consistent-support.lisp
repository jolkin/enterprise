;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014-15 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;; To Do:
;;; o Consider changing the call (CONSTRAINT-GUARD-TO-TRUTH-ASSIGNMENTS)
;;;   to a function called CONSTRAINT-GUARD-TO-STATE-ASSIGNMENT-W-TRUTH-DESCRIPTION
;;;   that is implemented based on STC-GUARD-TO-STATE-ASSIGNMENT-W-TRUTH-DESCRIPTION.
(defmethod externalize-conflict-element ((constraint-system conditional-constraint-system)
                                         conflict-element
                                         &key (return-original-conflict? nil) &allow-other-keys)
  "=> List
    Maps CONFLICT-ELEMENT of CONSTRAINT-SYSTEM from internal to external form.
    If CONFLICT-ELEMENT is a tautology, then its external form is +true+.
    Otherwise, its external form is a list, typically, of externalized assignments
    or constraints.
    See documentation string associated with defgeneric."
  (if (eql conflict-element +true+)
      (values +true+)
      (if (listp conflict-element)
          (values (list conflict-element))
          (if return-original-conflict?
              (values (append (list conflict-element)
                              (cc-guard-to-truth-assignments conflict-element)))
              (values (cc-guard-to-truth-assignments conflict-element))))))

;;; To Do:
;;; o Comparison should be specialized to an EQUAL-ASSIGNMENT function.
(defmethod equivalent-external-conflict-elements ((constraint-system conditional-constraint-system)
                                                  external-good1 external-good2)
  "=> T or Nil
   Returns T iff EXTERNAL-GOOD1 and EXTERNAL-GOOD2
   denote the same constraint in CONSTRAINT-SYSTEM.
   See documentation string associated with defgeneric."
  (values (equal external-good1 external-good2)))
