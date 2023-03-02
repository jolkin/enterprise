(in-package #:pike/test)

(def-suite :tests-odo-bdd
  :description "Tests Odo BDD implementation."
  :in :tests-pike)

(in-suite :tests-odo-bdd)


(defun setup-odo-bdd-tests ()
  "Creates a BDD Manager and compiled BDD node from an Odo CSP."
  (let* ((odo-csp (odo:make-csp))
         (R1 (odo:make-boolean-variable :name 'R1))
         (R2 (odo:make-boolean-variable :name 'R2))
         (R3 (odo:make-boolean-variable :name 'R3))
         (c1 (odo:make-constraint (odo:or (odo:equal R1 nil) (odo:equal R3 t) (odo:equal R2 t))))
         (c2 (odo:make-constraint (odo:equal R1 t))))
    (odo:state-space-add! odo-csp (list R1 R2 R3))
    (odo:add-constraint! odo-csp c1)
    (odo:add-constraint! odo-csp c2)

    (format t "CSP made")

    (odo-csp->pike-bdd odo-csp)))


(test pike-bdd-node->odo-bdd-node
  "Tests the Pike BDD Node to Odo BDD Node conversion."
  (multiple-value-bind (bm n) (setup-odo-bdd-tests)
    (let ((odo-n (pike-bdd-node->odo-bdd-node n)))
      (format t "Name: ~a~%" (odo:name odo-n))
      (odo:bdd-to-dot-stream odo-n t))

    (odo:bdd-to-dot-stream n t)

    (format t "~a~%" (odo:satisfiable-p n :bm bm))
    (format t "~a~%" (odo:entailed-p (get-bdd-terminal bm 1) :bm bm))
    (format t "~a~%" (odo:terminal-p (get-bdd-terminal bm 1)))))
