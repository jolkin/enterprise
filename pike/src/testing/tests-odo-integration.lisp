(in-package #:pike/test)

(def-suite :tests-odo-integration
  :description "Tests Pike Odo integration."
  :in :tests-pike)

(in-suite :tests-odo-integration)

(defun setup-odo-integration-tests-ss ()
  (let* ((ss (make-state-space-bits))
         (x (make-instance 'decision-variable
                           :name "x"
                           :domain (list "c1" "c2")))
         (y (make-instance 'decision-variable
                           :name "y"
                           :domain (list "c1" "c2" "∘")))
         (active_y (make-instance 'decision-variable
                           :name "active_y"
                           :domain (list "y" "n")))

         (odo-ss (odo:make-state-space)))
    (pike-add-variable! ss x)
    (pike-add-variable! ss y)
    (pike-add-variable! ss active_y)
    (values ss x y active_y odo-ss)))

(defun setup-odo-integration-tests-csp ()
  (multiple-value-bind (ss x y active_y odo-ss) (setup-odo-integration-tests-ss)
    (add-pike-vars-to-odo-ss (pike::state-space-bits-variables ss) odo-ss)
    (let ((odo-csp (odo:make-csp :state-space odo-ss)))
      (format nil "~a" active_y)
      (values x y odo-csp))))

(test pike-ss-to-odo-ss
  "Tests the translation of a Pike SS to an Odo SS, variable additions, etc."
  (multiple-value-bind (ss x y active_y odo-ss) (setup-odo-integration-tests-ss)
    ;; Add the variables to the Odo State Space
    (add-pike-vars-to-odo-ss (pike::state-space-bits-variables ss) odo-ss)

    ;; Check to see if pike-var->odo-var creates a variable
    (is-true (odo:variable-p (pike-var->odo-var x)))
    (is-true (odo:conditional-variable-p (pike-var->odo-var y))) ; conditional variable
    (is-true (odo:variable-p (pike-var->odo-var active_y)))

    ;; Check to see if variables added into the state space correctly
    (is-true (odo:equal-p (pike-var->odo-var x) (odo:state-space-get odo-ss "x")))

    ;; Confirm that the active_y variable is not in the state space
    (signals odo:state-space-error (odo:state-space-get odo-ss "active_y"))))

(test odo-boolean-var
  "Tests that Boolean variables are correctly turned into enumerated variables."
  (let* ((x (odo:make-boolean-variable :name 'x))
         (pike-x (odo-var->pike-var x)))
    (is (equal (decision-variable-values pike-x) '("y" "n")))))

(test pike-constraint-to-odo-csp
  "Tests the addition of simple constraints to a CSP."
  (multiple-value-bind (x y odo-csp) (setup-odo-integration-tests-csp)
    ;; Checks to see if the size of the odo csp changes when constraints are added.

    ;; Simple assignment constraint
    (add-pike-constraint-to-odo-csp (make-pike-constraint `(= ,y "c1")) odo-csp)
    (is-true (= (length (odo:constraint-list odo-csp)) 1))

    ;; Conditional Variable Checks
    ;; for every constraint with a conditional variable, we must encode a guard that states the constraint only holds if all of the conditional variables in the constraint are active. These checks ensure that the guard is correctly encoded.
    ;; this is only useful when converting from a Pike problem to an Odo CSP
    ;; Generally, we want to use the "odo semantics."
    (let* ((c (car (odo:constraint-list odo-csp)))
          (c-expr (odo:expression c)))
      (is-true (odo:application-expression-p c-expr))
      (is (odo:operator c-expr) "->")
      (is (odo:operator
           (car (odo:arguments c-expr))) "activep"))


    ;; Implication Constraint
    (add-pike-constraint-to-odo-csp (make-pike-constraint `(-> (= ,x "c1")
                                                               (= ,y "c2")))
                                    odo-csp)
    (is-true (= (length (odo:constraint-list odo-csp)) 2))

    ;; Conjunction Constraint
    (add-pike-constraint-to-odo-csp (make-pike-constraint `(and (= ,x "c2")
                                                                (= ,y "c1")))
                                    odo-csp)
    (is-true (= (length (odo:constraint-list odo-csp)) 3))

    ;; Disjunction Constraint
    (add-pike-constraint-to-odo-csp (make-pike-constraint `(or (= ,x "c2")
                                                                (= ,y "c1")))
                                    odo-csp)
    (is-true (= (length (odo:constraint-list odo-csp)) 4))
    ;; Negation Constraint
    (add-pike-constraint-to-odo-csp (make-pike-constraint `(not (= ,x "c1"))) odo-csp)
    (is-true (= (length (odo:constraint-list odo-csp)) 5))

    ;; Equivalence Constraint
    (add-pike-constraint-to-odo-csp (make-pike-constraint `(-> (= ,x "c1")
                                                               (= ,y "c2")))
                                    odo-csp)
    (is-true (= (length (odo:constraint-list odo-csp)) 6))))

(test odo-cons-to-pike-cons
  "Tests the Odo constraint to Pike constraint interface."
  (let* ((odo-csp (odo:make-csp))
         (R1 (odo:make-conditional-enumerated-variable :name 'R1 :members (list "c1" "c2" "c3")))
         (R2 (odo:make-conditional-enumerated-variable :name 'R2 :members (list "c1" "c2" "c3")))
         (R3 (odo:make-enumerated-variable :name 'R3 :members (list "c1" "c2" "c3")))
         (cons (odo:make-constraint (odo:or (odo:-> (odo:equal R1 "c1") (odo:equal R3 "c1")) (odo:equal R2 "c1")))))
    (odo:state-space-add! odo-csp (list R1 R2 R3))
    (odo:add-constraint! odo-csp cons)

    (is-true (equal (format nil "~A" (odo-constraint->pike-constraint cons))
                    "((active_R2=y ∧ active_R1=y) ⇒ ((R1=c1 ⇒ R3=c1) ∨ R2=c1))"))))

(test get-variables-from-constraint
  ;; Make CSP
  (let ((R1 (make-instance 'decision-variable
                           :name "R1"
                           :domain (list "y" "n")))
        (R2 (make-instance 'decision-variable
                           :name "R2"
                           :domain (list "y" "n")
                           :controllable? nil))
        (R3 (make-instance 'decision-variable
                           :name "R3"
                           :domain (list "y" "n")))

        constraint vars)

    (setf constraint (make-pike-constraint  `(->  (not (= ,R1 "y")) (and
                                                  (= ,R2 "y")
                                                  (= ,R3 "n")))))

    ;; Get variables
    (setf vars (get-variables-from-constraint constraint))

    ;; Check to see if the list of variables from the constraint (with duplicates removed)
    ;; contains all the variables in the constraint
    (is-false (set-exclusive-or (remove-duplicates vars) (list R1 R2 R3)))))

(test odo-csp-to-pike-ss-and-constraints
  "Tests the Odo CSP to Pike SS and constraints."
  (let* ((odo-csp (odo:make-csp))
         (R1 (odo:make-boolean-variable :name 'R1))
         (R2 (odo:make-conditional-boolean-variable :name 'R2))
         (R3 (odo:make-boolean-variable :name 'R3))
         (c1 (odo:make-constraint (odo:or (odo:equal R1 T) (odo:equal R3 T) (odo:equal R2 T))))
         (c2 (odo:make-constraint (odo:equal R1 T)))


         ;; Pike variables (for comparisons)
         (pike-R1 (odo-var->pike-var R1))
         (pike-R2 (odo-var->pike-var R2))
         (pike-R3 (odo-var->pike-var R3))
         (active_R2 (make-instance 'decision-variable
                                   :name "active_R2"
                                   :domain (list "y" "n"))))
    (odo:state-space-add! odo-csp (list R1 R2 R3))
    (odo:add-constraint! odo-csp c1)
    (odo:add-constraint! odo-csp c2)
    (multiple-value-bind (constraints pike-ss) (odo-csp->pike-ss-and-constraints odo-csp)
      ;; Check that added constraints are correct
      (is (set-equal (mapcar #'simplify-constraint! constraints)
                     (mapcar #'simplify-constraint!
                             (list (make-pike-constraint `(<-> (= ,active_R2 "y")
                                                               (or (= ,pike-R2 "y")
                                                                   (= ,pike-R2 "n"))))
                                   (make-pike-constraint `(= ,pike-R1 "y"))
                                   (make-pike-constraint `(-> (= ,active_R2 "y")
                                                              (or (= ,pike-R1 "y")
                                                                  (= ,pike-R3 "y")
                                                                  (= ,pike-R2 "y"))))))
                     :test #'equal
                     :key #'(lambda (x) (format nil "~A~%" x))))

      ;; Check that variables are in the state space
      (let* ((vars (state-space-bits-variables pike-ss))
             (names (mapcar #'decision-variable-name vars)))
        (is-true (member "R1" names :test #'string-equal))
        (is-true (member "R2" names :test #'string-equal))
        (is-true (member "R3" names :test #'string-equal))))))
