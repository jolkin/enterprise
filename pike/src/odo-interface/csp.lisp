(in-package #:pike)

;; Odo to Pike
(defun odo-csp->pike-ss-and-constraints (odo-csp &optional (canonicalize nil))
  "Converts an Odo CSP into a Pike State Space and list of
constraints. Pike then uses these to solve the problem.  If specified,
Pike will canonicalize the CSP."
  (let ((pike-ss (make-state-space-bits))
        constraints
        is-a-guard
        guard conditional-var)
    (dolist (constraint (odo:constraint-list odo-csp))
      (push (odo-constraint->pike-constraint constraint pike-ss) constraints))

    ;; If the variable is conditional, add the activity enforcement constraint
    ;; This constraint says that if the variable is active, then it will take one of its domain values
    (dolist (pike-var (state-space-bits-variables pike-ss))]
      (setf is-a-guard (position #\_ (decision-variable-name pike-var)))
      (when is-a-guard
        ;; The "guard" is the active_v variable
        (setf guard pike-var)
        ;; The conditional variable is the variable guarded by the active_v
        (setf conditional-var (find-variable pike-ss (subseq (decision-variable-name pike-var) (+ 1 is-a-guard))))
        ;; If a variable is conditional, then active_v is true <-> the variable must take some value from its domain
        (push (make-instance 'equivalence-constraint
                             :lhs (make-instance 'assignment-constraint :assignment (assignment guard "y"))
                             :rhs (make-instance 'disjunction-constraint
                                                 :disjuncts (loop for val in (decision-variable-values conditional-var) when (not (equal val "∘"))
                                                                  collect (make-instance 'assignment-constraint :assignment (assignment conditional-var val))))) constraints)))

    (values constraints pike-ss)))

(defun odo-csp->pike-bdd (odo-csp &optional (use-binaries t) (heuristic :default))
  "Takes an Odo CSP and returns a Pike BDD Manager and node representing
the conjunction of constraints."
  (let (bm bde pike-n)
  (multiple-value-bind (constraints pike-ss) (odo-csp->pike-ss-and-constraints odo-csp)
    (setf bm (create-bdd-manager))
    (setf bde (make-bdd-encoder :ss pike-ss :bm bm))
    (bdd-encoder-initialize bde
                            (pike::state-space-bits-variables pike-ss)
                            :use-binaries use-binaries
                            :variable-order-heuristic heuristic
                            :constraints constraints)
    (setf pike-n (pike::bdd-encoder-get-variable-constraints-bdd bde))
    (dolist (c constraints)
      (setf pike-n (bdd-and bm pike-n (pike::constraint->bdd bde c)))))
    (values bm pike-n)))

(defun solution->constraint (all-solutions pike-ss)
  "Turns an Odo CSP solution into a Pike constraint. This constraint
is a disjunction of assignments.  Redefines the inactive value so that
Pike can parse the variables better."
  (make-instance 'disjunction-constraint
                 :disjuncts (loop for sol in all-solutions
                                  collect (make-instance 'conjunction-constraint :conjuncts
                                                         (loop for ass in sol
                                                               collect (make-pike-constraint
                                                                        `(= ,(find-variable pike-ss  (format nil "~a" (car ass)))
                                                                            ,(redefine-inactive (cadr ass)))))))))


;; Pike to Odo
(defun add-pike-constraint-to-odo-csp (pike-constraint odo-csp)
  "Adds a Pike constraint to an ODO CSP."
  (let ((odo-constraint)
        (vars (list nil)))
    ;; Make an Odo constraint
    (setf odo-constraint (pike-constraint->odo-constraint pike-constraint odo-csp vars))
    (odo:add-constraint! odo-csp (odo:make-constraint odo-constraint))))

(defun is-pike-var-in-odo-csp (csp pike-var)
  "Takes in a pike var and an odo csp.
Returns T if pike var is already in odo-csp. Otherwise, returns NIL."
  (handler-case (odo:state-space-get
                 (odo:state-space csp)
                 (odo:name (pike-var->odo-var pike-var)))
    (odo::state-space-error ()
      (return-from is-pike-var-in-odo-csp nil)))
  t)

(defun get-pike-var-from-odo-csp (odo-csp pike-var)
  "If a pike var is in the odo-csp, return the odo-var from the odo-csp.
Otherwise, return NIL."
  (cond ((is-pike-var-in-odo-csp odo-csp pike-var)
         (odo:state-space-get (odo:state-space odo-csp)
                               (odo:name (pike-var->odo-var pike-var))))
        (t nil)))
