(in-package #:pike/test)

(def-suite :tests-odo-policy
  :description "Tests Pike Odo integration."
  :in :tests-pike)

(in-suite :tests-odo-policy)

(defun setup-odo-to-pike ()
  (let* ((H1 (odo:make-variable 'member :name 'H1 :members '(c1 c2) :uncontrollable-p t))
         (R1 (odo:make-conditional-variable 'member :name 'R1 :members '(c1 c2)))
         (R2 (odo:make-variable 'member :name 'R2 :members '(c1 c2)))
         (odo-ss (odo:make-state-space :variables (list R1 R2)))
         (c1 (odo:make-constraint (odo:-> (odo:equal H1 'c1) (odo:and (odo:equal R2 'c2) (odo:equal R1 'c1)))))
         (odo-csp (odo:make-csp :state-space odo-ss :constraints (list c1))))
    odo-csp))


(test odo-policy-1
  (let ((odo-csp (setup-odo-to-pike))
        (choice-variable-guards (make-hash-table :test #'eql))
        odo-cpt odo-bn H1 ckb)
    (multiple-value-bind (constraints pike-ss) (odo-csp->pike-ss-and-constraints odo-csp)
      (format t "~a~%" constraints)
      (setf H1 (odo:state-space-get odo-csp 'H1))
      (setf odo-cpt (odo:make-cpt-from-entries-list
                     :variable H1
                     :entries-list '((c1 () 0.6)
                                     (c2 () 0.4))))
      (setf odo-bn (odo:make-bayes-net :all-variables (list H1)
                                       :cpts (list odo-cpt)))

      (setf ckb (odo->pike :odo-csp odo-csp
                           :odo-cc (odo:make-chance-constraint :constraints (odo:constraint-list odo-csp)
                                                               :failure-probability 0.1)
                           :odo-bn odo-bn
                           :variable-total-ordering (odo:state-space-list odo-csp)))

      (with-slots (pike::ss pike::node-correct) ckb
        (format t "~a~%" (state-space-bits-variables pike::ss))
        (format t "~a~%" ckb)
        (bdd-to-dot-stream pike::node-correct t)))))
