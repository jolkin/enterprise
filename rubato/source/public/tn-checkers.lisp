(in-package #:rubato/public)

(defclass rubato-checker ()
  ((pstn :reader checker/pstn
         :initarg :temporal-network
         :type temporal-network)))

(defclass static-rubato-checker (rubato-checker) ())

(defclass dynamic-rubato-checker (rubato-checker) ())

(defmethod temporal-network-consistent-with-chance-constraint?
           ((checker rubato-checker) (cc chance-constraint)
            &rest args)
  (declare (ignore args))
  (multiple-value-bind (foundp
                        risk-allocation-ht stnu
                        conflict-set infeasible-constraints variables-ht)
      (funcall (etypecase checker
                 (static-rubato-checker #'run-static-rubato)
                 (dynamic-rubato-checker #'run-dynamic-rubato))
               (checker/pstn checker) cc)
    (declare (ignore risk-allocation-ht))
    (declare (ignore stnu))
    (declare (ignore infeasible-constraints))
    (declare (ignore variables-ht))
    (values foundp conflict-set)))
