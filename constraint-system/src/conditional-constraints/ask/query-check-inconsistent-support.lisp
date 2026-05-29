(in-package :CS)

;;; To Do:
;;; o Consider changing the call (CONSTRAINT-GUARD-TO-TRUTH-ASSIGNMENTS)
;;;   to a function called CONSTRAINT-GUARD-TO-STATE-ASSIGNMENT-W-TRUTH-DESCRIPTION
;;;   that is implemented based on STC-GUARD-TO-STATE-ASSIGNMENT-W-TRUTH-DESCRIPTION.
(defmethod externalize-good-element ((constraint-system conditional-constraint-system)
                                     good-element)
  "=> List
    Maps GOOD-ELEMENT of CONSTRAINT-SYSTEM from internal to external form.
    If GOOD-ELEMENT is a tautology, then its external form is +TRUE+.
    Otherwise, its external form is a list, typically, of externalized assignments
    or constraints.
    See documentation string associated with defgeneric."

  (if (eql good-element +true+)
      (values +true+)
      (values (cc-guard-to-truth-assignments good-element))))

;;; To Do:
;;; o Comparison should be specialized to an EQUAL-ASSIGNMENT function.
(defmethod equivalent-external-good-elements ((constraint-system conditional-constraint-system)
                                              external-good1 external-good2)
  "=> T or Nil
   Returns T iff EXTERNAL-GOOD1 and EXTERNAL-GOOD2
   denote the same constraint in CONSTRAINT-SYSTEM.
   See documentation string associated with defgeneric."
  (values (equal external-good1 external-good2)))
