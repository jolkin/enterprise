(uiop:define-package #:opsat-v3/test/search/dfs
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/search/dfs)

(def-suite :opsat-v3/search/dfs :in :opsat-v3)
(in-suite :opsat-v3/search/dfs)

(test dfs-linear-eq-test
  "Test depth-first search option on linear equality constraint"
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable 'integer :name :x :min 0 :max 2))
        (y (odo:make-variable 'integer :name :y :min 0 :max 2))
        (all-correct-solutions `(((:x 0) (:y 2))
                                 ((:x 1) (:y 1))
                                 ((:x 2) (:y 0))))
        (all-solver-solutions nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:linear-= (list 1 1)
                                                (list (odo:state-space-get csp :x)
                                                      (odo:state-space-get csp :y))
                                                2)))

    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-solutions
      (loop
        :for solution := (next-solution solver)
        :while solution
        :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-solutions all-solver-solutions
                                   :test (lambda (a b)
                                           (alexandria:set-equal a b :test #'equal))))))

(test dfs-all-diff-test
  "Test depth-first search option on all-diff constraint"
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable-vector 3 'integer :name :x :min 0 :max 2))
        (all-correct-3var-solutions `((((:x 0) 0) ((:x 1) 1) ((:x 2) 2))
                                      (((:x 0) 0) ((:x 1) 2) ((:x 2) 1))
                                      (((:x 0) 1) ((:x 1) 0) ((:x 2) 2))
                                      (((:x 0) 1) ((:x 1) 2) ((:x 2) 0))
                                      (((:x 0) 2) ((:x 1) 0) ((:x 2) 1))
                                      (((:x 0) 2) ((:x 1) 1) ((:x 2) 0))))
        (all-correct-1var-solutions `((((:x 0) 0))
                                      (((:x 0) 1))
                                      (((:x 0) 2))))
        (all-solver-3var-solutions nil)
        (all-solver-1var-solutions nil))
    (odo:state-space-add! csp x)
    (odo:add-constraint! csp (odo:make-constraint (odo:all-diff x)))

    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-3var-solutions
          (loop
             :for solution := (next-solution solver)
             :while solution
             :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-3var-solutions all-solver-3var-solutions
                                   :test (lambda (a b)
                                           (alexandria:set-equal a b :test #'equal))))

    (setf solver (make-csp-solver csp :search-method :depth-first
                                  :output-variables (list (odo:state-space-get csp `(:x, 0)))))
    (setf all-solver-1var-solutions
          (loop
             :for solution := (next-solution solver)
             :while solution
             :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-1var-solutions all-solver-1var-solutions :test #'equal))))

(test dfs-boolean-or-test
  "Test depth-first search option on boolean-or constraint"
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable-vector 2 'boolean :name :x))
        (all-correct-2var-solutions `((((:x 0) nil) ((:x 1) t))
                                      (((:x 0) t) ((:x 1) nil))
                                      (((:x 0) t) ((:x 1) t))))
        (all-solver-2var-solutions nil)
        (all-correct-1var-solutions `((((:x 0) nil) ((:x 1) t))
                                      (((:x 0) t))))
        (all-solver-1var-solutions nil))
    (odo:state-space-add! csp x)
    (odo:add-constraint! csp
                     (odo:make-constraint (apply #'odo:or (coerce x 'list))))

    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-2var-solutions
          (loop
             :for solution := (next-solution solver)
             :while solution
             :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is (alexandria:set-equal all-correct-2var-solutions all-solver-2var-solutions
                              :test (lambda (a b)
                                      (alexandria:set-equal a b :test #'equal))))

    (setf solver (make-csp-solver csp :search-method :depth-first
                                  :output-variables (list (odo:state-space-get csp `(:x, 0)))))
    (setf all-solver-1var-solutions
          (loop
             :for solution := (next-solution solver)
             :while solution
             :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is (alexandria:set-equal all-correct-1var-solutions all-solver-1var-solutions
                              :test (lambda (a b)
                                      (alexandria:set-equal a b :test #'equal))))))
