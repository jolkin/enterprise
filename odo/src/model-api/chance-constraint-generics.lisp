(in-package #:odo/model-api)

(defsection @odo/model-api/chance-constraint-generics (:title "State Plans")
  "This section defines the generic functions related to chance constraints. Chance
constraints can be added to problems such as a state plan or a csp."

  "#### Modifiers ####"
  (odo:add-chance-constraint! generic-function)
  (odo:remove-chance-constraint! generic-function)
  "#### Iterators ####"
  (odo:chance-constraint-iterator generic-function)
  "#### Properties ####"
  (odo:get-chance-constraint generic-function)
  (odo:chance-constraint-list generic-function))

(defgeneric odo:add-chance-constraint! (state-plan-or-csp &rest chance-constraints)
  (:documentation
   "Adds the provided chance constraints to `STATE-PLAN` or `CSP`."))

(defgeneric odo:remove-chance-constraint! (state-plan-or-csp &rest chance-constraints)
  (:documentation
   "Remove the provided chance constraints from `STATE-PLAN` or `CSP`."))

(defgeneric odo:chance-constraint-iterator (state-plan-or-csp)
  (:documentation
   "Return an iterator following the `@ODO/UTILS/ITER` API. Each call to the
iterator returns a single chance constraint."))

(defgeneric odo:chance-constraint-list (state-plan-or-csp)
  (:documentation
   "Returns two values. The first is a list of the chance constraints in
`STATE-PLAN` or `CSP`. The second is T if the list is freshly consed, and NIL
otherwise.")
  (:method (state-plan-or-csp)
    (values (odo:it-list (odo:chance-constraint-iterator state-plan-or-csp)) t)))

(defgeneric odo:get-chance-constraint (state-plan-or-csp name
                                       &optional missing-error-p missing-value)
  (:documentation "Find and return the chance constraint with `NAME`.

If no chance constraint exists with `NAME`, and `MISSING-ERROR-P` is T (the
default), then a `CSP-ERROR` raised. Otherwise, `MISSING-VALUE` is
returned."))
