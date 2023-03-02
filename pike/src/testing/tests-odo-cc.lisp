(in-package #:pike/test)

(def-suite :tests-odo-cc
  :description "tests odo chance constraint."
  :in :tests-pike)

(in-suite :tests-odo-cc)

(test test-cc
  (let* ((R1 (odo:make-boolean-variable :name 'R1))
         (c1 (odo:make-constraint (odo:equal R1 t)))
         (cc (odo:make-chance-constraint :name 'cc :constraints (list c1) :failure-probability 0.95))
         (odo-csp (odo:make-csp
                   :state-space (odo:make-state-space :variables (list R1))
                   :constraints (list c1))))
    (is (= 0.95 (odo-cc->pike-cc cc odo-csp)))))
