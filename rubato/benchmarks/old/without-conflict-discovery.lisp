;;;; This file implements Simon's chance-constrained scheduler, which
;;;; does not discover temporal conflicts.

(in-package #:rubato/benchmarks/old)

(defun without-conflict-discovery (pstn cc &key run-record)

  (let (total-start total-end
        master-start master-end)
    (setf total-start (get-internal-run-time))

  (multiple-value-bind (stnu pstn-stnu-ht) (map-pstn-to-stnu pstn)
    (let* ((cc-satisfied-p nil)
           (system (make-num-opt-problem :name :risk-allocation))
           (stnu-variable-ht (add-stnu-variables system stnu))
           (initial-point-ht (extract-assignment stnu stnu-variable-ht)))
      (add-cc-constraint system cc pstn-stnu-ht stnu-variable-ht
                         :use-union-bound-p t)
      (add-objective! system :expression 0)
      (multiple-value-bind (stn sources) (reformulate-sc stnu)
        (let ((event-variable-ht (add-event-variables system stn)))
          (loop for variable being the hash-values in event-variable-ht do
            (setf (gethash variable initial-point-ht) 0))
          (add-temporal-constraint
           system stnu-variable-ht stn sources event-variable-ht)))
      (setf cc-satisfied-p
            (let* ((solver (get-solver system :preferred :ipopt))
                   (status (let (value1)
                             (setf master-start (get-internal-run-time))
                             (setf value1
                                   (solve solver
                                          :initial-point
                                          (make-hash-table-grounding
                                           initial-point-ht)))
                             (setf master-end (get-internal-run-time))
                             value1))
                   (assignment (assignment (get-solution solver))))
              (or (eql status *status-optimal*)
                  (eql status *status-numeric-best*))))
      (setf total-end (get-internal-run-time))
      (when (not (null run-record))
        (setf (feasiblep run-record) cc-satisfied-p)
        (setf (total-runtime run-record) (float (/ (- total-end total-start)
                                                   internal-time-units-per-second)))
        (nconc (master-runtimes run-record) (list (float (/ (- master-end master-start)
                                                            internal-time-units-per-second))))
        (nconc (subproblem-runtimes run-record) (list 0))
        (setf (num-iterations run-record) 1))
      (values cc-satisfied-p stnu)))))

(defun add-event-variables (system stn)
  (let ((event-variable-ht (make-hash-table :test #'equal)))
    (dolist (event (temporal-network-events stn))
      (let ((event-var (add-continuous-variable! system)))
        (setf (gethash event event-variable-ht) event-var)))
    event-variable-ht))

(defun add-temporal-constraint
    (system stnu-variable-ht stn sources event-variable-ht)
  (dolist (constraint (temporal-network-constraints stn))
    (let* ((start (temporal-constraint-start constraint))
           (end (temporal-constraint-end constraint))
           (start-var (gethash (temporal-constraint-start constraint) event-variable-ht))
           (end-var (gethash end event-variable-ht))
           (lb-stnu-edges (gethash (list constraint :lb) sources))
           (ub-stnu-edges (gethash (list constraint :ub) sources))
           (negative-lb-weight (extract-stnu-weight-expression
                                lb-stnu-edges
                                stnu-variable-ht))
           (ub-weight (extract-stnu-weight-expression
                       ub-stnu-edges
                       stnu-variable-ht)))
      (add-constraint! system
                       :expression (e- (e- end-var start-var) ub-weight)
                       :ub 0)
      (add-constraint! system
                       :expression (e+ (e- end-var start-var) negative-lb-weight)
                       :lb 0))))

(defun extract-stnu-weight-expression (stnu-edges stnu-variable-ht)
  (let ((total-weight 0))
    (dolist (edge stnu-edges)
      (destructuring-bind (constraint bound) edge
        (let ((duration (temporal-constraint-duration constraint))
              edge-weight)
          (cond
            ((temporal-duration-controllable? duration)
              (cond
                ((eql bound :lb)
                  (setf edge-weight (e- (duration-lower-bound duration))))
                ((eql bound :ub)
                  (setf edge-weight (duration-upper-bound duration)))))
            ((not (temporal-duration-controllable? duration))
              (cond
                ((eql bound :lb)
                  (setf edge-weight (gethash edge stnu-variable-ht)))
                ((eql bound :ub)
                  (setf edge-weight (e- (gethash edge stnu-variable-ht)))))))
          (setf total-weight (e+ total-weight edge-weight)))))
    total-weight))
