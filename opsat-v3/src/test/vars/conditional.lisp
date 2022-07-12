(uiop:define-package #:opsat-v3/test/vars/conditional
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/vars/conditional)

(def-suite :opsat-v3/vars/conditional :in :opsat-v3)
(in-suite :opsat-v3/vars/conditional)

(test simple-conditional-var
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable 'member :name :x :members '(a b c)))
        (y (odo:make-conditional-variable 'member :name :y :members '(a b)))
        (all-correct-solutions `(((:x a) (:y ,odo:+variable-inactive-value+))
                                 ((:x b) (:y ,odo:+variable-inactive-value+))
                                 ((:x c) (:y a))
                                 ((:x c) (:y b))))
        (all-solver-solutions nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:<-> (odo:equal x 'c) (odo:activep y))))
    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-solutions
          (loop
            :for solution := (next-solution solver)
            :while solution
            :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-solutions all-solver-solutions
                                   :test (lambda (a b)
                                           (alexandria:set-equal a b :test #'equal))))))

(test simple-conditional-var-2
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable 'integer :name :x :min 0 :max 2))
        (y (odo:make-conditional-variable 'integer :name :y :min 0 :max 1))
        (all-correct-solutions `(((:x 0) (:y ,odo:+variable-inactive-value+))
                                 ((:x 1) (:y ,odo:+variable-inactive-value+))
                                 ((:x 2) (:y 0))
                                 ((:x 2) (:y 1))))
        (all-solver-solutions nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:<-> (odo:equal x 2)
                                           (odo:activep y))))
    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-solutions
          (loop
            :for solution := (next-solution solver)
            :while solution
            :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-solutions all-solver-solutions
                                   :test (lambda (a b)
                                           (alexandria:set-equal a b :test #'equal))))))

(test simple-conditional-var-3
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable 'boolean :name :x))
        (y (odo:make-conditional-variable 'boolean :name :y))
        (all-correct-solutions `(((:x nil) (:y ,odo:+variable-inactive-value+))
                                 ((:x t) (:y t))
                                 ((:x t) (:y nil))))
        (all-solver-solutions nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:<-> x (odo:activep y))))
    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-solutions
          (loop
            :for solution := (next-solution solver)
            :while solution
            :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-solutions all-solver-solutions
                                   :test (lambda (a b)
                                           (alexandria:set-equal a b :test #'equal))))))

(test all-diff-conditional-var-1
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable 'member :name :x :members '(a b c)))
        (y (odo:make-variable 'member :name :y :members '(a b)))
        (z (odo:make-conditional-variable 'member :name :z :members '(c)))
        (all-correct-solutions `(((:x a) (:y b) (:z ,odo:+variable-inactive-value+))
                                 ((:x b) (:y a) (:z ,odo:+variable-inactive-value+))))
        (all-solver-solutions nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)

    (odo:add-constraint! csp
                     (odo:make-constraint (odo:<-> (odo:equal x 'c)
                                           (odo:activep z))))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:all-diff (list x y z))))
    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-solutions
          (loop
            :for solution := (next-solution solver)
            :while solution
            :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-solutions all-solver-solutions
                                   :test (lambda (a b)
                                           (alexandria:set-equal a b :test #'equal))))))

(test all-diff-conditional-var-2
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable 'member :name :x :members '(a b c)))
        (y (odo:make-variable 'member :name :y :members '(a b c)))
        (z (odo:make-conditional-variable 'member :name :z :members '(c)))
        (all-correct-solutions `(((:x a) (:y b) (:z ,odo:+variable-inactive-value+))
                                 ((:x a) (:y c) (:z ,odo:+variable-inactive-value+))
                                 ((:x b) (:y a) (:z ,odo:+variable-inactive-value+))
                                 ((:x b) (:y c) (:z ,odo:+variable-inactive-value+))))
        (all-solver-solutions nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)

    (odo:add-constraint! csp
                     (odo:make-constraint (odo:<-> (odo:equal x 'c)
                                           (odo:activep z))))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:all-diff (list x y z))))
    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-solutions
          (loop
            :for solution := (next-solution solver)
            :while solution
            :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-solutions all-solver-solutions
                                   :test (lambda (a b)
                                           (alexandria:set-equal a b :test #'equal))))))

(test all-diff-conditional-var-3
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable 'member :name :x :members '(a b c)))
        (y (odo:make-variable 'member :name :y :members '(a b)))
        (z (odo:make-conditional-variable 'member :name :z :members '(c)))
        (w (odo:make-conditional-variable 'member :name :w :members '(c)))
        (all-correct-solutions `(((:x a) (:y b)
                                  (:z ,odo:+variable-inactive-value+)
                                  (:w ,odo:+variable-inactive-value+))
                                 ((:x b) (:y a)
                                  (:z ,odo:+variable-inactive-value+)
                                  (:w ,odo:+variable-inactive-value+))))
        (all-solver-solutions nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:state-space-add! csp w)

    (odo:add-constraint! csp
                     (odo:make-constraint (odo:<-> (odo:equal x 'c)
                                           (odo:activep z))))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:<-> (odo:equal x 'c)
                                           (odo:activep w))))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:all-diff (list x y z w))))
    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-solutions
          (loop
            :for solution := (next-solution solver)
            :while solution
            :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-solutions all-solver-solutions
                                   :test (lambda (a b)
                                           (alexandria:set-equal a b :test #'equal))))))

(test all-diff-conditional-var-4
  (let ((csp (odo:make-csp))
        (solver)
        (x (odo:make-variable 'member :name :x :members '(a b c)))
        (y (odo:make-variable 'member :name :y :members '(b)))
        (z (odo:make-conditional-variable 'member :name :z :members '(b)))
        (all-correct-solutions `(((:x a) (:y b) (:z ,odo:+variable-inactive-value+))))
        (all-solver-solutions nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)

    (odo:add-constraint! csp
                     (odo:make-constraint (odo:<-> (odo:equal x 'c)
                                           (odo:activep z))))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:all-diff (list x y z))))
    (setf solver (make-csp-solver csp :search-method :depth-first))
    (setf all-solver-solutions
          (loop
            :for solution := (next-solution solver)
            :while solution
            :collect (odo:externalize-state-space solution :alist :assigned-p t)))
    (is-true (alexandria:set-equal all-correct-solutions all-solver-solutions
                                   :test (lambda (a b)
                                           (alexandria:set-equal a b :test #'equal))))))
