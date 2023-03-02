(in-package #:rubato/solvers)

(defun call-nonlinear-solver (variables constraints initial-point-ht)
  ;; Initialize num-opt problem and variable/constraints mappings.
  (let ((num-opt-problem (make-instance 'num-opt-problem))
        (varmap (make-hash-table :test #'eql))
        (cmap (make-hash-table :test #'equal))
        (num-opt-initpt-ht (make-hash-table :test #'eql)))

    ;; Map input variables into the num-opt problem.
    (dolist (v variables)
      (let ((nv (map-variable-to-num-opt v)))
        (setf (gethash v varmap) nv)
        (add-variable! num-opt-problem nv)))

    ;; Map input constraints into the num-opt problem.
    (dolist (c constraints)
      (let ((nc (map-expression-to-num-opt c :varmap varmap)))
        (setf (gethash c cmap) nc)
        (add-constraint! num-opt-problem nc)))

    ;; Set up the objective and initial point.
    (setf (objective num-opt-problem)
          (make-instance 'expression-objective :expression 0))
    (dolist (v variables)
      (let ((nv (gethash v varmap))
            (val (gethash v initial-point-ht)))
        (setf (gethash nv num-opt-initpt-ht) val)))

    ;; Send the problem to Ipopt.
    (let* ((solver (make-instance 'ipopt-solver :problem num-opt-problem))
           (result (solve solver :initial-point (make-hash-table-grounding
                                                 num-opt-initpt-ht))))
      (if (or (eql result +status-optimal+)
              (eql result +status-numeric-best+))

          ;; Map solution back onto the input variables.
          (let ((solution (get-solution solver))
                (assignment-ht (make-hash-table :test #'eql)))
            (maphash (lambda (v nv)
                       (setf (gethash v assignment-ht)
                             (assignment solution nv)))
                     varmap)
            (values t assignment-ht nil))

          ;; Return infeasible set (currently everything) if no solution.
          (values nil nil constraints)))))
