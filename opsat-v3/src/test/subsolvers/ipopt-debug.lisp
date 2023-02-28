(uiop:define-package #:opsat-v3/test/subsolvers/ipopt-debug
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:anaphora)
  (:import-from #:odo)
  (:import-from #:num-opt
                #:e+
                #:e*
                #:ecdf
                #:e-))

(in-package :opsat-v3/test/subsolvers/ipopt-debug)

(def-suite :opsat-v3/subsolvers/ipopt-debug :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/ipopt-debug)

(defun formulate-problem ()
  (let* ((problem (make-instance 'num-opt:num-opt-problem))
         (var1 (make-instance 'num-opt:continuous-variable
                              :lower-bound 0
                              :upper-bound 100000
                              :name "var1"))
         (var-ub (make-instance 'num-opt:continuous-variable
                              :lower-bound 0
                              :upper-bound 100000
                              :name "var-lb"))
         (var-lb (make-instance 'num-opt:continuous-variable
                              :lower-bound 0
                              :upper-bound 100000
                              :name "var-ub"))
         (initial-point-ht (make-hash-table))
         (dist (make-instance 'probability-distribution:normal-distribution
                              :mean 25
                              :variance 25))
         (c1 (make-instance 'num-opt:expression-constraint
                            :expression (e- 1 (e- (ecdf dist var-ub)
                                                  (ecdf dist var-lb)))
                            :upper-bound 0.05))
         (c2 (make-instance 'num-opt:expression-constraint
                            :expression (e- var-ub var-lb)
                            :lower-bound 0))
         (c3 (make-instance 'num-opt:expression-constraint
                            :expression (e+ (e* var1 1))
                            :lower-bound 1.000001)))
    (dolist (v (list var1 var-ub var-lb))
      (num-opt:add-variable! problem v))
    (dolist (v
             ;; works
             ;; (list c1 c2)
             ;; works
             ;; (list c3)
             ;; doesn't work
             (list c1 c2 c3))
      (num-opt:add-constraint! problem v))
    (setf (gethash var1 initial-point-ht) 0.0
          (gethash var-lb initial-point-ht) 15.0
          (gethash var-ub initial-point-ht) 35.0)
    (setf (num-opt:objective problem)
          (make-instance 'num-opt:expression-objective
                         :expression (e+ 0 (e* var1 1))
                         :maximize? nil))
    (let* ((solver (make-instance 'num-opt:ipopt-solver :problem problem))
           (return-status (num-opt:solve solver
                                         :initial-point (num-opt:make-hash-table-grounding initial-point-ht)))
           (sol (num-opt:get-solution solver)))
      (when sol
        (format t "var1: ~A~%" (num-opt:assignment sol var1))
        (format t "var-lb: ~A~%" (num-opt:assignment sol var-lb))
        (format t "var-ub: ~A~%" (num-opt:assignment sol var-ub)))
      (values return-status sol))))

(test test-ipopt
  (multiple-value-bind (status sol)
      (formulate-problem)
    ;; TODO: test does not pass
    ;; (is (equalp status num-opt:+status-optimal+))
    nil))
