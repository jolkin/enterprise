(in-package #:pike)

;; Odo to Pike
(defun odo-constraint->pike-constraint (odo-constraint &optional pike-ss)
  "Converts an Odo constraint into a Pike constraint."
  (let (pc conditional-vars)
    ;; If a state space isn't provided, create one for the conditional variable guard
    (if (not pike-ss)
        (setf pike-ss (make-state-space-bits)))
    ;; Call helper function to generate the unmodified constraint expression
    (setf pc (oc->pc-helper (odo:expression odo-constraint) pike-ss))

    (setf conditional-vars (remove-if-not #'(lambda (v) (search "active" (decision-variable-name v)))
                                          (state-space-bits-variables pike-ss)))

    ;; The semantics between Pike and Odo differ slightly (see pg. 218-219 of Steve's thesis)
    ;; In order to correctly convert an Odo constraint that contains conditional variables into a Pike constraint,
    ;; we need to modify the semantics via a "guard" so that constraints are always active regardless of the
    ;; activity of the variables in its scope))

    ;; This is accomplished by going through the variables that are added to the state space
    ;; and seeing if any are conditional
    ;; Need to benchmark; may be slow
    (if conditional-vars
          (let ((guard (make-instance 'conjunction-constraint
                                      :conjuncts (mapcar #'(lambda (x) (make-pike-constraint `(= ,x "y")))
                                                         (remove-if-not #'(lambda (v) (search "active" (decision-variable-name v)))
                                                                        (state-space-bits-variables pike-ss))))))
            (setf pc (make-instance 'implication-constraint
                                    :implicant guard
                                    :consequent pc))))
    pc))

(defun oc->pc-helper (constraint-expression &optional pike-ss)
  "Helper for `odo-constraint->pike-constraint. Currently handles equality, negation, implication
equivalence, conjunction, and disjunction constraints. Searches for variables in existing pike state
space and adds if not present."
  (let (pike-constraint)
    ;; If the constraint-expression is just a variable, we want to assign it to the value "True"
    (if (odo:variable-p constraint-expression)
        (let ((var (odo-var->pike-var constraint-expression)))
          (if pike-ss
              (handler-case (setf var (find-variable pike-ss (decision-variable-name var)))
                (variable-not-found-error (c)
                  (declare (ignore c))
                  (add-odo-vars-to-pike-ss (list constraint-expression) pike-ss))))
          (setf pike-constraint (make-instance 'assignment-constraint
                                               :assignment (assignment var T)))))

        (case (odo:operator constraint-expression)
          ;; Base Case: Assignment Constraint
          (odo:equal (let ((val (cadr (odo:arguments constraint-expression)))
                               (odo-var (car (odo:arguments constraint-expression)))
                               var)

                           (add-odo-vars-to-pike-ss (list odo-var) pike-ss)
                           (setf var (find-variable pike-ss (decision-variable-name (odo-var->pike-var odo-var))))

                           ;; if the variable is boolean, we want to turn it to y/n
                           (cond ((eq val T)
                                  (setf val "y"))
                                 ((null val)
                                  (setf val "n")))

                           (setf pike-constraint  (make-instance 'assignment-constraint
                                                                :assignment (assignment var val)))))

          (odo:not (let ((expression (car (odo:arguments constraint-expression))))
                     (setf pike-constraint (make-instance 'negation-constraint
                                                          :expression (oc->pc-helper expression pike-ss)))))

          (odo:-> (let ((implicant (car (odo:arguments constraint-expression)))
                        (consequent (cadr (odo:arguments constraint-expression))))
                    (setf pike-constraint (make-instance 'implication-constraint
                                                         :implicant (oc->pc-helper implicant pike-ss)
                                                         :consequent (oc->pc-helper consequent pike-ss)))))

          (odo:<-> (let ((lhs (car (odo:arguments constraint-expression)))
                         (rhs (cadr (odo:arguments constraint-expression))))
                     (setf pike-constraint (make-instance 'equivalence-constraint
                                                          :lhs (oc->pc-helper lhs pike-ss)
                                                          :rhs (oc->pc-helper rhs pike-ss)))))

          (odo:and (let (conjuncts)
                         (setf conjuncts
                               (mapcar (lambda (e) (funcall 'oc->pc-helper e pike-ss))
                                       (odo:arguments constraint-expression)))
                         (setf pike-constraint (make-instance 'conjunction-constraint
                                                              :conjuncts conjuncts))))

          (odo:or (let (disjuncts)
                        (setf disjuncts
                              (mapcar (lambda (e) (funcall 'oc->pc-helper e pike-ss))
                                      (odo:arguments constraint-expression)))
                        (setf pike-constraint (make-instance 'disjunction-constraint
                                                             :disjuncts disjuncts)))))
  pike-constraint))

(defun odo-cc->pike-cc (odo-cc &optional odo-csp)
  "Converts an Odo Chance Constraint to a Pike Chance Constraint. If
  `ODO-CSP` is provided, verify that `ODO-CC` constraints cover the
  entire CSP and throw error if not. A pike-cc is just a float."
  (when odo-csp
      (assert (= (length (odo:constraint-list odo-cc)) (length (odo:constraint-list odo-csp)))
              nil "The odo-cc does not cover all the constraints in the Odo CSP!"))

  (odo:failure-probability odo-cc))



;; Pike to Odo
(defun pike-constraint->odo-constraint (pike-constraint csp vars)
  "Converts a Pike constraint to an Odo constraint."
  (let (odo-constraint)
    (typecase pike-constraint
      ;; Base Case: Assignment Constraint (x = a)
      (assignment-constraint
       (let ((var (assignment-variable (assignment-constraint-assignment pike-constraint)))
             (val (assignment-value (assignment-constraint-assignment pike-constraint))))
         ;; if the variable is not an activity variable, create an assignment constraint
         ;; otherwise, create an activity constraint
         (if (not (search "active" (decision-variable-name var) :test #'equal))
             (let ((odo-var (get-pike-var-from-odo-csp csp var)))
               (if (odo:conditional-variable-p odo-var)
                   ;; An assignment in a Pike constraint implicitly means that the variable is active
                   ;; Odo constraints do not work like this (can satisfy constraints vacuously)
                   ;; To work around this, we add the constraint that every time a variable is assigned
                   ;; (and it is conditional), it must also be active.
                   (setf odo-constraint (odo:and (odo:equal odo-var val) (odo:activep odo-var)))
                   (setf odo-constraint (odo:equal odo-var val))))
             (let* ((pike-name (decision-variable-name var))
                    (pos (search "_" pike-name :test #'equal))
                    (odo-name (subseq pike-name (+ 1 pos)))
                    (odo-var (odo:state-space-get csp odo-name)))
               (setf odo-constraint (odo:activep odo-var))))))

      ;; Implication Constraint (x -> a)
      (implication-constraint
       (let* ((implicant) (consequent)) ; convert implicant and consequent to odo constraints
         (setf implicant (pike-constraint->odo-constraint
                          (implication-constraint-implicant pike-constraint) csp vars))
         (setf consequent (pike-constraint->odo-constraint
                           (implication-constraint-consequent pike-constraint) csp vars))
         ;; Eliminating the implication (because (a -> b) <-> ((not a) or b))
         ;; There is a bug in the Odo transformation library which does not handle nested implications.
         ;; To handle this, we simply convert implications to their CNF.
         ;; Potential TODO is to fix Odo so this works better.
         (setf odo-constraint (odo:or (odo:not implicant) consequent))))


      ;; TODO: Constant Constraint (T or F)
      (constant-constraint (error "Constant Constraint conversion not implemented!"))

      ;; Conjunction Constraint (x ∧ a)
      (conjunction-constraint
       (let (conjuncts)
         (setf conjuncts ; turns every pike constraint within conjunction into odo constraint
                (mapcar (lambda (e) (funcall 'pike-constraint->odo-constraint e csp vars))
                        (conjunction-constraint-conjuncts pike-constraint)))
         (setf odo-constraint (apply #'odo:and conjuncts))))

      ;; Disjunction Constraint (x ∨ a)
      (disjunction-constraint
       (let (disjuncts)
         (setf disjuncts
               (mapcar (lambda (e) (funcall #'pike-constraint->odo-constraint e csp vars))
                         (disjunction-constraint-disjuncts pike-constraint)))
         (setf odo-constraint (apply #'odo:or disjuncts))))

      ;; Negation Constraint (NOT x)
      (negation-constraint
       (setf odo-constraint (odo:not
                             (pike-constraint->odo-constraint
                              (negation-constraint-expression pike-constraint) csp vars))))

      ;; Equivalence Constraint (x <-> a)
      (equivalence-constraint
       (let* ((lhs) (rhs))
         (setf lhs (pike-constraint->odo-constraint
                    (equivalence-constraint-lhs pike-constraint) csp vars))
         (setf rhs (pike-constraint->odo-constraint
                    (equivalence-constraint-rhs pike-constraint) csp vars))
         ;; Also convert equivalences to CNF (for similar Odo bug as implication)
         (setf odo-constraint (odo:and (odo:or (odo:not lhs) rhs) (odo:or (odo:not rhs) lhs)))))

      ;; TODO: Conflict Constraint
      (conflict-constraint (error "Conflict constraint not implemented!")))
    odo-constraint))
