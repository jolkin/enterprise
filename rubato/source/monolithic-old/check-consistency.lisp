(in-package #:rubato/monolithic-old)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; HELPER FUNCTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun make-risk-allocation-ht (solution pstn-to-stnu stnu-variables)
  (let ((risk-allocation-ht (make-hash-table :test #'equal)))
    (maphash
     #'(lambda (pstn-constraint stnu-constraint)
         (when (typep pstn-constraint 'probabilistic-temporal-constraint)
           (let ((lb-var (gethash (list stnu-constraint :lb) stnu-variables))
                 (ub-var (gethash (list stnu-constraint :ub) stnu-variables)))
             (setf (gethash pstn-constraint risk-allocation-ht)
                   (list (assignment solution lb-var)
                         (assignment solution ub-var))))))
     pstn-to-stnu)
    risk-allocation-ht))

(defun map-cycle-into-network (cycle network)
  (mapcar
   #'(lambda (distance-graph-edge)
       (destructuring-bind (constraint direction) distance-graph-edge
         `(,(find-temporal-constraint network (id constraint))
           ,direction)))
   cycle))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; MAIN ALGORITHM
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defparameter *max-iterations* 100)

(defun check-chance-constrained-temporal-consistency (pstn chance-constraints)
  (let* ((foundp)
         (risk-allocation-ht)
         (conflict-set)
         (infeasible-constraints)
         (infeasibility-variables-ht)
         (temporal-cycles)
         (pstn-to-stnu (make-hash-table :test #'eql))
         (stnu-variables (make-hash-table :test #'equal))
         (variable-assignments (make-hash-table :test #'eql))
         (stnu (make-stnu-from-pstn pstn :mapping pstn-to-stnu))
         (constraint-program (make-instance 'num-opt-problem)))

    ;; Initialize the constraint program with risk allocation
    ;; variables and chance constraints.
    (setf (objective constraint-program)
          (make-instance 'expression-objective :expression 0))
    (add-stnu-variables constraint-program stnu
                        :mapping stnu-variables
                        :initializing variable-assignments)
    (dolist (chance-constraint chance-constraints)
      (add-chance-constraint constraint-program chance-constraint pstn
                             pstn-to-stnu stnu-variables))

    ;; Solve the constraint program. If it is infeasible,
    ;; then our problem has no solution.
    (dotimes (iteration *max-iterations*)
      (let* ((solver (make-instance 'ipopt-solver :problem constraint-program))
             (status (solve solver :initial-point (make-hash-table-grounding
                                                   variable-assignments)))
             (solution (get-solution solver)))
        (when (not (or (eql status +status-optimal+)
                       (eql status +status-numeric-best+)))
          (setf stnu nil)
          (setf conflict-set
                (apply #'append chance-constraints temporal-cycles))
          (setf infeasible-constraints
                (num-opt/models::constraints constraint-program))
          (setf infeasibility-variables-ht
                (make-hash-table :test #'eql))
          (return))

        ;; If the constraint program was feasible, check
        ;; the implied STNU for strong controllability. If so,
        ;; we have a valid solution.
        (update-stnu stnu-variables solution)
        (multiple-value-bind (controllablep stnu-negative-cycle)
            (strongly-controllable? stnu)
          (when controllablep
            (setf foundp t)
            (setf risk-allocation-ht
                  (make-risk-allocation-ht solution
                                           pstn-to-stnu stnu-variables))
            (return))

          ;; If the STNU was not controllable, insert the temporal
          ;; conflict into the constraint program.
          (add-cycle-constraint constraint-program
                                stnu-negative-cycle stnu-variables)
          (push (map-cycle-into-network stnu-negative-cycle pstn)
                temporal-cycles))))

    (values foundp
            risk-allocation-ht stnu
            conflict-set
            infeasible-constraints infeasibility-variables-ht)))

(defmethod %run-static-rubato (pstn chance-constraint
                               (implementation (eql :monolithic-old)))
  (check-chance-constrained-temporal-consistency pstn
                                                 (list chance-constraint)))
