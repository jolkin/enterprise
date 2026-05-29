(uiop:define-package #:opsat-v3/propagation/props/all-diff-except/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/all-diff-except/value))

(in-package #:opsat-v3/propagation/props/all-diff-except/all)

(defsection @opsat-v3-dev/propagation/props/all-diff-except (:title "all-diff-except propagation")
  "This section describes constraint-system's support for the
all-diff-except predicate."
  (make-propagator/all-diff-except function))

(defvar *all-diff-except-propagator-type* :value)

(defun make-propagator/all-diff-except (vars value
                                        &optional (propagator-type *all-diff-except-propagator-type*))
  (ecase propagator-type
    (:value
     (make-all-diff-except-value-propagator vars value))))
