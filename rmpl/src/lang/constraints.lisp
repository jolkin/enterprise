(uiop:define-package #:rmpl/lang/constraints
    (:use #:cl
          #:rmpl/doc)
  (:import-from #:odo)
  (:import-from #:rmpl/lang/symbol-defs
                #:*default-temporal-constraint-from*
                #:*default-temporal-constraint-to*
                #:simple
                #:simple-temporal
                #:relaxable))

(in-package #:rmpl/lang/constraints)

(defsection @rmpl/lang/constraints (:title "RMPL Constraints")
  "This section describes the constraints that can be written in RMPL.

Implementation detail (that may change): Currently all constraints return an
Odo expression. This allows for easier nesting of expressions."
  (*default-temporal-constraint-from* variable)
  (*default-temporal-constraint-to* variable)
  (simple-temporal function)
  (relaxable function))

(defvar *default-temporal-constraint-from* nil
  "The default event used for the ~:FROM~ argument for temporal constraints.")

(defvar *default-temporal-constraint-to* nil
  "The default event used for the ~:TO~ argument for temporal constraints.")

(defun simple-temporal (&key (lower-bound 0)
                          (upper-bound odo:+infinity+)
                          (from *default-temporal-constraint-from*)
                          (to *default-temporal-constraint-to*)
                          (min-observation-delay 0)
                          (max-observation-delay 0)

                          (contingent-p nil))
  "A constraint representing a simple temporal constraint."
  (let ((out (odo:make-constraint (odo:simple-temporal from to
                                            :lower-bound lower-bound
                                            :upper-bound upper-bound
                                            :min-observation-delay min-observation-delay
                                            :max-observation-delay max-observation-delay)
                                  :contingent-p contingent-p)))
    out))

(defun simple (&rest args)
  "Alias for `simple-temporal'"
  (apply #'simple-temporal args))

(defun relaxable (constraint &rest rest)
  (let ((odo-constraint (odo:make-constraint constraint)))
    (setf (odo:annotation odo-constraint :relaxable) t)
    (setf (odo:annotation odo-constraint :relaxable-args) rest)
    odo-constraint))
