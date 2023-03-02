(in-package #:pike/test)

(def-suite :tests-odo-bayes
  :description "Tests Odo Bayesian Network, CPT, and Influence Diagram implementation."
  :in :tests-pike)

(in-suite :tests-odo-bayes)

(test odo-cpt-to-pike-cpt
  "Tests the odo-cpt->pike-cpt function."
  (let* ((x (odo:make-enumerated-variable :name 'x :members (list 1 2)))
         (y (odo:make-enumerated-variable :name 'y :members (list 1 2)))
         (parent-entries '((1 (2) 0.95) (1 (1) 0.55) (2 (1) 0.45) (2 (2) 0.05)))
         (cpt-1 (odo:make-cpt-from-entries-list
                 :variable x
                 :parents (list y)
                 :entries-list parent-entries))
         (odo-ss (odo:make-state-space :variables (list x y)))

         ;; Create the Pike Conversion for testing
         (pike-ss (odo-ss->pike-ss odo-ss))
         (pike-cpt-1 (odo-cpt->pike-cpt cpt-1 pike-ss))

         ;; This should be illegal
         (odo-entries (mapcar (lambda (x) (cons (list* (first x) (second x)) (third x)))
                              (list (odo:scope cpt-1)))))

    ;; Test odo:equal-p for CPTs
    (is (odo:equal-p pike-cpt-1
                     (odo-cpt->pike-cpt cpt-1)))

    ;; Test that the cpt-variables are equal
    ;; CPT Variable
    (is (odo:equal-p (odo-var->pike-var (odo:query-variable cpt-1)) (cpt-variable pike-cpt-1)))

    ;; CPT Parents
    (is (alexandria:set-equal (cpt-parents pike-cpt-1)
                              (mapcar #'odo-var->pike-var (odo:parents cpt-1))
                              :test #'odo:equal-p))

    ;; Test that the CPT has the correct values
    (is (alexandria:set-equal (alexandria:hash-table-alist (cpt-entries pike-cpt-1))
                              odo-entries
                              :test #'odo:equal-p))))

(test odo-id-to-pike-id
  "Tests the odo-id->pike-id function."
  (let* ((x (odo:make-boolean-variable :name 'x))
         (y (odo:make-boolean-variable :name 'y :uncontrollable-p t))
         (cpt (odo:make-uniform-cpt y nil))
         (id (odo:make-influence-diagram
              :all-variables (list x y)
              :information-arcs (list (list x y))
              :cpts (list cpt)))

         (pike-id (odo-id->pike-id id))
         (pike-x (odo-var->pike-var x))
         (pike-y (odo-var->pike-var y))
         arcs)

    ;; Test odo:equal-p for IDs
    (is (odo:equal-p pike-id
                         (odo-id->pike-id id)))

    ;; Confirm all variables are the same
    (is (set-equal (pike::bayesian-network-variables pike-id)
                   (list pike-x pike-y)
                   :test #'odo:equal-p))

    ;; Confirm decision variables are the same
    (is (set-equal (pike::influence-diagram-decision-variables pike-id)
                   (list pike-x)
                   :test #'odo:equal-p))

    ;; Confirm stochastic variables are the same
    (is (set-equal (pike::influence-diagram-stochastic-variables pike-id)
                   (list pike-y)
                   :test #'odo:equal-p))

    ;; Confirm the CPTs are the same
    (is (set-equal (pike::conditional-probability-tables pike-id)
                   (list (odo-cpt->pike-cpt cpt))
                   :test #'odo:equal-p))

    ;; Confirm arcs are the same
    (setf arcs (pike::influence-diagram-information-arcs pike-id))
    (is (set-equal arcs
                   (list (list (odo-var->pike-var x) (odo-var->pike-var y)))
                   :test #'odo:equal-p))))

(test odo-bn-to-pike-bn
  "Tests the odo-bn->pike-bn function."
  (let* ((x (odo:make-enumerated-variable :name 'x :members '(c1 c2)))
         (y (odo:make-enumerated-variable :name 'y :members '(c1 c2 c3)))
         (cpt-1 (odo:make-uniform-cpt x (list y)))
         (cpt-2 (odo:make-uniform-cpt y nil))
         (odo-bn (odo:make-bayes-net
                  :all-variables (list x y)
                  :cpts (list cpt-1 cpt-2)))
         ;; Pike Equivalences (for comparison)
         (pike-bn (odo-bn->pike-bn odo-bn))
         (pike-x (odo-var->pike-var x))
         (pike-y (odo-var->pike-var y)))

    ;; Confirm that all variables are the same
    (is (set-equal (pike::bayesian-network-variables pike-bn)
                   (list pike-x pike-y)
                   :test #'odo:equal-p))

    ;; Confirm the CPTs are the same
    (is (set-equal (pike::conditional-probability-tables pike-bn)
                   (list (odo-cpt->pike-cpt cpt-1) (odo-cpt->pike-cpt cpt-2))
                   :test #'odo:equal-p))

    ;; Test odo-equal-p for BNs
    (is (odo:equal-p pike-bn
                         (odo-bn->pike-bn odo-bn)))))
