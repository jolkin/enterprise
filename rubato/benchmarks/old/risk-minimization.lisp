;;;; This file implements Tsamardinos's risk minimization scheduler.

(in-package #:rubato/benchmarks/old)

(defun risk-minimization (pstn cc &key run-record)

  (let (total-start total-end
        master-start master-end)
    (setf total-start (get-internal-run-time))

  (multiple-value-bind (stnu pstn-stnu-ht) (map-pstn-to-stnu pstn)
    (let* ((cc-satisfied-p nil)
           (system (make-num-opt-problem :name :risk-allocation))
           (stnu-variable-ht (add-stnu-variables system stnu))
           (initial-point-ht (extract-assignment stnu stnu-variable-ht)))
      (add-risk-objective system cc pstn-stnu-ht stnu-variable-ht
                         :use-union-bound-p t)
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

(defun add-risk-objective (system cc pstn-stnu-ht stnu-variable-ht
                           &key (use-union-bound-p nil))
  (destructuring-bind (risk-bound durations) cc
    (let ((individual-confidences ()))
      (dolist (duration durations)
        (setf individual-confidences
              (append individual-confidences
                      (list (express-confidence duration
                                                pstn-stnu-ht
                                                stnu-variable-ht)))))
      (if use-union-bound-p
          (progn
            (let ((individual-risks ()))
              (dolist (confidence-expr individual-confidences)
                (setf individual-risks (append individual-risks
                                               (list (e- 1 confidence-expr)))))
              (add-objective! system
                              :expression (apply #'e+ individual-risks)
                              :maximize? nil)))
          (add-objective! system
                          :expression (apply #'e* individual-confidences)
                          :maximize? t)))))
