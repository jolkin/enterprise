(uiop:define-package #:opsat-v3/odo/canonicalize
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/constraint-system/simple-propagation
          #:anaphora
          #:alexandria
          #:iterate)
  (:shadow #:median)
  (:import-from #:odo))

(in-package #:opsat-v3/odo/canonicalize)

(defsection @cs-dev/odo/canonicalize (:title "CSP canonicalization")
  "Odo allows many things that make sense in terms of ease of
modeling, but can make the solving process harder. This section
describes the canonicalization process that constraint-system uses to
transform CSPs into a form that is more easily solvable."
  (*canonicalization-transforms* variable)
  (canonicalize-csp function)
  (canonicalize-variable function)
  (canonicalize-constraint function))

(defparameter *canonicalization-transforms*
  (list (make-instance 'odo:enums-to-ints)
        (make-instance 'odo:booleanize-conjunctions)
        (make-instance 'odo:booleanize-disjunctions)
        (make-instance 'odo:booleanize-reifs)
        (make-instance 'odo:expression-to-references))
  "The transforms needed to canonicalize a CSP.
1. Convert all enumerated variables to integer variables.
2. Convert all conjunction predicates to boolean-and predicates.
3. Convert all disjunction predicates to boolean-or predicates.
4. Convert all reifs to reifs with a single boolean on at least one side.
5. Convert all expressions (only objective functions at the time of writing)
   to refer to variables by name instead of raw pointers.")

(defun canonicalize-csp (csp constraint-system-desc)
  "Apply the series of `*CANONICALIZATION-TRANSFORMS*` to convert the CSP
into the canonical form that OpSAT wants. Include the `TEMPORAL-TO-LINEAR`
transform only if there is no other method (e.g., propagator or subsolver)
for handling temporal constraints."
  ;;(break "canonicalizing csp")
  (let ((transforms *canonicalization-transforms*))
    (when (and (not (simple-propagation/use-itc-propagator-p
                     constraint-system-desc))
               (not (simple-propagation/use-temporal-network-solver-p
                     constraint-system-desc)))
      (push (make-instance 'odo:temporal-to-linear) transforms))
    (odo:transform-csp transforms csp)))

(defun canonicalize-variable (var enum-map)
  "Apply the `ODO:ENUMS-TO-INTS` transform to VAR using ENUM-MAP. This converts
enumerated variables to integers if necessary, and otherwise just copies the
variable."
  (odo:transform-csp/variable (make-instance 'odo:enums-to-ints) var :enum-map enum-map))

(defun canonicalize-constraint (c to-csp &optional constraint-system-desc)
  "Apply `*CANONICALIZATION-TRANSFORMS*` to C. As in `CANONICALIZE-CSP`,
include the `TEMPORAL-TO-LINEAR` transform if there is no method for
handling temporal constraints directly."
  (let ((transforms *canonicalization-transforms*))
    (when (and (not (simple-propagation/use-itc-propagator-p
                     constraint-system-desc))
               (not (simple-propagation/use-temporal-network-solver-p
                     constraint-system-desc)))
      (push (make-instance 'odo:temporal-to-linear) transforms))
    (odo:transform-csp/constraint transforms c :destination-csp to-csp)))
