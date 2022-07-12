(uiop:define-package #:opsat-v3/test/subsolvers/ipopt
    (:use #:cl
          #:fiveam
          #:odo
          #:opsat-v3
          #:opsat-v3/test/defs))

(in-package #:opsat-v3/test/subsolvers/ipopt)

(def-suite :opsat-v3/subsolvers/ipopt :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/ipopt)

(test ipopt-subsolve-0
  (let ((example-csp (odo:make-csp))
        (x (odo:make-variable 'real :max 1e6 :min 0 :name :x))
        (y (odo:make-variable 'real :max 1e6 :min 0 :name :y))
        (solver)
        (sol))
    (dolist (v (list x y))
      (odo:state-space-add! example-csp v))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:linear->= (list 1) (list y) 0.95)))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:normal-cdf-= 100 5 x y)))
    (setf solver (make-csp-solver example-csp :numeric-solver :ipopt))
    (setf sol (next-solution solver))
    (mapc (lambda (c)
            (is (odo:eval-expression (odo:expression c))))
          (odo:constraint-list sol))))

(test ipopt-subsolve-1
  "Example risk allocation: fitting two flows on a link. Bandwidths are
probabilistic. Find link bw bound as y, and flow bw as x1 and x2, with
associated risk allocations qy, qx1, qx2."
  (let ((example-csp (odo:make-csp))
        (x1 (odo:make-variable 'real :max 1e6 :min 0 :name :x1))
        (x2 (odo:make-variable 'real :max 1e6 :min 0 :name :x2))
        (y (odo:make-variable 'real :max 1e6 :min 0 :name :y))
        (qx1 (odo:make-variable 'real :max 1 :min 0 :name :qx1))
        (qx2 (odo:make-variable 'real :max 1 :min 0 :name :qx2))
        (qy (odo:make-variable 'real :max 1 :min 0 :name :qy))
        (solver)
        (sol))
    (dolist (v (list x1 x2 y qx1 qx2 qy))
      (odo:state-space-add! example-csp v))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:linear->= (list 1 -1 -1) (list y x1 x2) 0)))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:linear->= (list -1 1 1) (list qy qx1 qx2) (- 0.075 1))))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:normal-cdf-= 100 5 y qy)))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:normal-cdf-= 90 0.0001 x1 qx1)))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:normal-cdf-= 1 0.0001 x2 qx2)))
    (setf solver (make-csp-solver example-csp :numeric-solver :ipopt))
    (setf sol (next-solution solver))
    (mapc (lambda (c)
            (is (odo:eval-expression (odo:expression c))))
          (odo:constraint-list sol))))

(test ipopt-subsolve-2
  "test with a half-reif"
  (let ((example-csp (odo:make-csp))
        (x (odo:make-variable 'real :max 1e6 :min 0 :name :x))
        (y (odo:make-variable 'real :max 1e6 :min 0 :name :y))
        (z (odo:make-variable 'integer :min 2 :max 3 :name :z))
        (w (odo:make-variable 'integer :min 4 :max 5 :name :w))
        (solver)
        (sol))
    (dolist (v (list x y z w))
      (odo:state-space-add! example-csp v))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:-> (odo:linear-> (list 1 -1) (list w z) 0)
                                          (odo:linear->= (list 1) (list y) 0.95))))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:normal-cdf-= 100 5 x y)))
    (setf solver (make-csp-solver example-csp :numeric-solver :ipopt))
    (setf sol (next-solution solver))
    (mapc (lambda (c)
            (is (odo:eval-expression (odo:expression c))))
          (odo:constraint-list sol))))

(test ipopt-subsolve-3
  "test with a full-reif"
  (let ((example-csp (odo:make-csp))
        (x (odo:make-variable 'real :max 1e6 :min 0 :name :x))
        (y (odo:make-variable 'real :max 1e6 :min 0 :name :y))
        (z (odo:make-variable 'integer :min 2 :max 3 :name :z))
        (w (odo:make-variable 'integer :min 4 :max 5 :name :w))
        (solver)
        (sol))
    (dolist (v (list x y z w))
      (odo:state-space-add! example-csp v))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:<-> (odo:linear-> (list 1 -1) (list w z) 0)
                                           (odo:linear->= (list 1) (list y) 0.95))))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:normal-cdf-= 100 5 x y)))
    (setf solver (make-csp-solver example-csp :numeric-solver :ipopt))
    (setf sol (next-solution solver))
    (mapc (lambda (c)
            (is (odo:eval-expression (odo:expression c))))
          (odo:constraint-list sol))))

(test ipopt-subsolve-4
  "impossible problem"
  (let ((example-csp (odo:make-csp))
        (x (odo:make-variable 'real :max 1e6 :min 0 :name :x))
        (y (odo:make-variable 'real :max 1e6 :min 0 :name :y))
        (solver)
        (sol))
    (dolist (v (list x y))
      (odo:state-space-add! example-csp v))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:linear->= (list 1) (list y) 1.5)))
    (odo:add-constraint! example-csp
                     (odo:make-constraint (odo:normal-cdf-= 100 5 x y)))
    (setf solver (make-csp-solver example-csp :numeric-solver :ipopt))
    (setf sol (next-solution solver))
    (is-false sol)))
