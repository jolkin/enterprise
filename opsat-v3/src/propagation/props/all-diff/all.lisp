(uiop:define-package #:opsat-v3/propagation/props/all-diff/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/propagation/props/all-diff/value
          #:opsat-v3/propagation/props/all-diff/domain)
  (:import-from #:odo
                #:conditional-variable-p))

(in-package #:opsat-v3/propagation/props/all-diff/all)

(setup-logger)

(defsection @opsat-v3-dev/propagation/props/all-diff (:title "All-diff propagation")
  "This section describes constraint-system's support for the all-diff
predicate."
  (make-propagator/all-diff function))

(defvar *all-diff-propagator-type* :value)

(defun make-propagator/all-diff (vars &optional (propagator-type *all-diff-propagator-type*))
  (ecase propagator-type
    (:value
     (make-all-diff-value-propagator vars))
    (:domain
     (if (some #'conditional-variable-p vars)
         (progn
           (log-warn "All-diff domain propagator currently doesn't support conditional variables. Falling back to the value propagator.")
           (make-all-diff-value-propagator vars))
         (make-all-diff-domain-propagator vars)))))
