(in-package #:rubato/tests/solvers)

(in-suite rubato/solvers/nonlinear-programming)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; NUM-OPT DIRECT TESTS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-test num-opt/single-activity ()
  (let* ((problem (make-instance 'num-opt-problem))
         (x1 (make-instance 'continuous-variable :name :x1 :lower-bound 0))
         (x2 (make-instance 'continuous-variable :name :x2 :lower-bound 0)))
    (setf (objective problem) (make-instance 'expression-objective
                                             :expression 0))
    (add-variable! problem x1)
    (add-variable! problem x2)
    (add-constraint! problem (make-instance 'expression-constraint
                                            :expression (e- x2 x1)
                                            :lower-bound 0))
    (add-constraint! problem (make-instance 'expression-constraint
                                            :expression (e- 60 x2)
                                            :lower-bound 0))
    (let* ((distribution (make-instance 'normal-distribution
                                        :mean 50 :variance (square 5)))
           (likelihood (e- (ecdf distribution x2) (ecdf distribution x1))))
      (add-constraint! problem (make-instance 'expression-constraint
                                              :expression likelihood
                                              :lower-bound 0.95))
      (let ((initial-point (make-hash-table :test #'eql)))
        (setf (gethash x1 initial-point) 45
              (gethash x2 initial-point) 55)
        (let* ((solver (make-instance 'ipopt-solver :problem problem))
               (status (solve solver :initial-point (make-hash-table-grounding
                                                     initial-point)))
               (solution (get-solution solver)))
          (is (or (eql status +status-optimal+)
                  (eql status +status-numeric-best+)))
          (is (<= 0.95 (- (funcall (cdf distribution)
                                   (assignment solution x2))
                          (funcall (cdf distribution)
                                   (assignment solution x1))))))))))

(def-test num-opt/two-activities ()
  (let* ((problem (make-instance 'num-opt-problem))
         (x1 (make-instance 'continuous-variable :name :x1 :lower-bound 0))
         (x2 (make-instance 'continuous-variable :name :x2 :lower-bound 0))
         (x3 (make-instance 'continuous-variable :name :x3 :lower-bound 0))
         (x4 (make-instance 'continuous-variable :name :x4 :lower-bound 0)))
    (setf (objective problem) (make-instance 'expression-objective
                                             :expression 0))
    (add-variable! problem x1)
    (add-variable! problem x2)
    (add-variable! problem x3)
    (add-variable! problem x4)
    (add-constraint! problem (make-instance 'expression-constraint
                                            :expression (e- x2 x1)
                                            :lower-bound 0))
    (add-constraint! problem (make-instance 'expression-constraint
                                            :expression (e- x4 x3)
                                            :lower-bound 0))
    (add-constraint! problem (make-instance 'expression-constraint
                                            :expression (e- 60 x2 x4)
                                            :lower-bound 0))
    (let* ((distribution1 (make-instance 'normal-distribution
                                         :mean 15 :variance (square 5)))
           (distribution2 (make-instance 'normal-distribution
                                         :mean 25 :variance (square 5)))
           (likelihood1 (e- (ecdf distribution1 x2) (ecdf distribution1 x1)))
           (likelihood2 (e- (ecdf distribution2 x4) (ecdf distribution2 x3)))
           (total-likelihood (e* likelihood1 likelihood2)))
      (add-constraint! problem (make-instance 'expression-constraint
                                              :expression total-likelihood
                                              :lower-bound 0.95))
      (let ((initial-point (make-hash-table :test #'eql)))
        (setf (gethash x1 initial-point) 10
              (gethash x2 initial-point) 20
              (gethash x3 initial-point) 20
              (gethash x4 initial-point) 30)
        (let* ((solver (make-instance 'ipopt-solver :problem problem))
               (status (solve solver :initial-point (make-hash-table-grounding
                                                     initial-point)))
               (solution (get-solution solver)))
          (is (or (eql status +status-optimal+)
                  (eql status +status-numeric-best+)))
          (is (<= 0.95 (* (- (funcall (cdf distribution1)
                                      (assignment solution x2))
                              (funcall (cdf distribution1)
                                      (assignment solution x1)))
                          (- (funcall (cdf distribution2)
                                      (assignment solution x4))
                              (funcall (cdf distribution2)
                                      (assignment solution x3)))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; VARIABLE/CONSTRAINT TRANSLATION TESTS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-test translation/single-activity ()
  (let* ((x1 (make-risk-allocation-variable :lower-bound 0))
         (x2 (make-risk-allocation-variable :lower-bound 0))
         (dist (make-instance 'normal-distribution
                              :mean 50 :variance (square 5)))
         (cc `(:<= (:+ (:cdf ,dist ,x1) (:- 1 (:cdf ,dist ,x2)))
                   0.05))
         (c1 `(:>= (:- ,x2 ,x1) 0))
         (c2 `(:>= (:- 60 ,x2) 0))
         (variables `(,x1 ,x2))
         (constraints `(,cc ,c1 ,c2))
         (initial-point-ht (make-hash-table :test #'equal)))
    (setf (gethash x1 initial-point-ht) 45
          (gethash x2 initial-point-ht) 55)
    (multiple-value-bind (solutionp assignment-ht infeasible-constraints)
        (call-nonlinear-solver variables constraints initial-point-ht)
      (is-true solutionp)
      (is (<= (+ (funcall (cdf dist) (gethash x2 assignment-ht))
                 (1- (funcall (cdf dist) (gethash x1 assignment-ht))))
              0.95))
      (is (null infeasible-constraints)))

    (initialize-instance dist :mean (mean dist) :variance (square 10))
    (multiple-value-bind (solutionp assignment-ht infeasible-constraints)
        (call-nonlinear-solver variables constraints initial-point-ht)
      (is-false solutionp)
      (is (null assignment-ht))
      (is (equal infeasible-constraints constraints)))))

(def-test translation/two-activities ()
  (let* ((x1 (make-risk-allocation-variable :lower-bound 0))
         (x2 (make-risk-allocation-variable :lower-bound 0))
         (x3 (make-risk-allocation-variable :lower-bound 0))
         (x4 (make-risk-allocation-variable :lower-bound 0))
         (dist1 (make-instance 'normal-distribution
                               :mean 15 :variance (square 5)))
         (dist2 (make-instance 'normal-distribution
                               :mean 25 :variance (square 5)))
         (cc `(:<= (:+ (:cdf ,dist1 ,x1) (:- 1 (:cdf ,dist1 ,x2))
                       (:cdf ,dist2 ,x3) (:- 1 (:cdf ,dist2 ,x4)))
                   0.05))
         (c1 `(:>= (:- ,x2 ,x1) 0))
         (c2 `(:>= (:- ,x4 ,x3) 0))
         (c3 `(:>= (:- 60 ,x2 ,x4) 0))
         (variables `(,x1 ,x2 ,x3 ,x4))
         (constraints `(,cc ,c1 ,c2 ,c3))
         (initial-point-ht (make-hash-table :test #'equal)))
    (setf (gethash x1 initial-point-ht) 10
          (gethash x2 initial-point-ht) 20
          (gethash x3 initial-point-ht) 20
          (gethash x4 initial-point-ht) 30)
    (multiple-value-bind (solutionp assignment-ht infeasible-constraints)
        (call-nonlinear-solver variables constraints initial-point-ht)
      (is-true solutionp)
      (is (<= (+ (funcall (cdf dist1) (gethash x1 assignment-ht))
                 (1- (funcall (cdf dist1) (gethash x2 assignment-ht)))
                 (funcall (cdf dist2) (gethash x3 assignment-ht))
                 (1- (funcall (cdf dist2) (gethash x4 assignment-ht))))
              0.05))
      (is (null infeasible-constraints)))

    (initialize-instance dist1 :mean (mean dist1) :variance (square 10))
    (multiple-value-bind (solutionp assignment-ht infeasible-constraints)
        (call-nonlinear-solver variables constraints initial-point-ht)
      (is-false solutionp)
      (is (null assignment-ht))
      (is (equal infeasible-constraints constraints)))

    (initialize-instance dist1 :mean (mean dist1) :variance (square 5))
    (initialize-instance dist2 :mean (mean dist2) :variance (square 10))
    (multiple-value-bind (solutionp assignment-ht infeasible-constraints)
        (call-nonlinear-solver variables constraints initial-point-ht)
      (is-false solutionp)
      (is (null assignment-ht))
      (is (equal infeasible-constraints constraints)))))
