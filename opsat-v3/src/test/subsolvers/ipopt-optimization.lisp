(uiop:define-package #:opsat-v3/test/subsolvers/ipopt-optimization
    (:use #:cl
          #:fiveam
          #:odo
          #:opsat-v3
          #:opsat-v3/test/defs))

(in-package #:opsat-v3/test/subsolvers/ipopt-optimization)

(def-suite :opsat-v3/subsolvers/ipopt-optimization :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/ipopt-optimization)

;; TODO: treat sol as the best bound.

(test ipopt-optimization-0
  "test that by default, all discrete and continuous variables are assigned (as conventional for csp problems), also test that continuous variable is optimized with a given objective function (single odo variable) and a constraint."
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'real :min 0 :max 100 :name :x))
        (y (odo:make-variable 'boolean :name :y))
        (solver))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp (odo:make-constraint (odo:linear->= (list 1) (list x) 5)))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) x)
    (setf solver (make-csp-solver csp :numeric-solver :ipopt))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (odo:assigned-p (odo:state-space-get sol :x)))
      (is-true (< (abs (- (odo:assigned-value (odo:state-space-get sol :x))
                          5.0d0))
                  0.000001)))))

(test ipopt-optimization-1
  "test that with output variables given, the right variables are assigned value. Also test that continuous variable is optimized with a given objective function (single odo variable) and a constraint."
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'real :min 5 :max 100 :name :x))
        (y (odo:make-variable 'boolean :name :y))
        (solver))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp (odo:make-constraint (odo:linear->= (list 1) (list x) 5)))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) x)
    (setf solver (make-csp-solver csp :numeric-solver :ipopt
                                  :output-variables (list x)))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :x)))
      (is-true (not (odo:assigned-p (odo:state-space-get sol :y))))
      (is-true (< (abs (- (odo:assigned-value (odo:state-space-get sol :x))
                          5.0d0))
                  0.000001)))

    (setf solver (make-csp-solver csp :numeric-solver :ipopt
                                  :output-variables (list y)))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (not (odo:assigned-p (odo:state-space-get sol :x)))))))

(test ipopt-optimization-2
  "test that continuous variable is optimized with a given MAXIMIZING objective function (single odo variable)."
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'real :min 0 :max 100 :name :x))
        (y (odo:make-variable 'boolean :name :y))
        (solver))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp (odo:make-constraint (odo:linear-<= (list 1) (list x) 50)))
    (setf (odo:objective-goal csp) :maximize)
    (setf (odo:objective-function csp) x)
    (setf solver (make-csp-solver csp :numeric-solver :ipopt))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :x)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (< (abs (- (odo:assigned-value (odo:state-space-get sol :x))
                          50.0d0))
                  0.000001)))))

(test ipopt-optimization-3
  "test that with output variables given, the right variables are assigned value. Also test that continuous variable is optimized with a given objective function (single odo variable) even if not associated with a constraint."
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'real :min 5 :max 100 :name :x))
        (y (odo:make-variable 'boolean :name :y))
        (solver))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) x)
    (setf solver (make-csp-solver csp :numeric-solver :ipopt
                                  :output-variables (list x)))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :x)))
      (is-true (not (odo:assigned-p (odo:state-space-get sol :y))))
      (is-true (< (abs (- (odo:assigned-value (odo:state-space-get sol :x))
                          5.0d0))
                  0.000001)))

    (setf solver (make-csp-solver csp :numeric-solver :ipopt))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (odo:assigned-p (odo:state-space-get sol :x)))
      (is-true (< (abs (- (odo:assigned-value (odo:state-space-get sol :x))
                          5.0d0))
                  0.000001)))))

(test ipopt-optimization-4
  "test that the optimal bound is used in searching for solutions using a-star."
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'real :min 0 :max 100 :name :x))
        (y (odo:make-variable 'integer :min 0 :max 1 :name :y))
        (solver))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp (odo:make-constraint (odo:-> (odo:equal y 0)
                                              (odo:linear->= (list 1) (list x) 5))))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) x)
    (setf solver (make-csp-solver csp :numeric-solver :ipopt
                                  :search-method :a-star
                                  :output-variables (list y)))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :y)) 1))
      (is-true (not (odo:assigned-p (odo:state-space-get sol :x)))))))

 (test ipopt-optimization-5
  "test that the optimal bound is used in searching for solutions using branch and bound."
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'real :min 0 :max 100 :name :x))
        (y (odo:make-variable 'integer :min 0 :max 1 :name :y))
        (solver))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp (odo:make-constraint (odo:-> (odo:equal y 0)
                                              (odo:linear->= (list 1) (list x) 5))))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) x)
    (setf solver (make-csp-solver csp :numeric-solver :ipopt
                                  :search-method :branch-and-bound
                                  :output-variables (list y)))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :y)) 0))
      (is-true (not (odo:assigned-p (odo:state-space-get sol :x)))))

    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :y)) 1))
      (is-true (not (odo:assigned-p (odo:state-space-get sol :x)))))))

(test ipopt-optimization-6
  "test using objective function using odo-expression"
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'real :min 0 :max 100 :name :x))
        (y (odo:make-variable 'integer :min 0 :max 1 :name :y))
        (solver))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp (odo:make-constraint (odo:-> (odo:equal y 0)
                                              (odo:linear->= (list 1) (list x) 5))))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) x)
    (setf solver (make-csp-solver csp :numeric-solver :ipopt
                                  :search-method :branch-and-bound
                                  :output-variables (list y)))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :y)) 0))
      (is-true (not (odo:assigned-p (odo:state-space-get sol :x)))))

    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :y)) 1))
      (is-true (not (odo:assigned-p (odo:state-space-get sol :x)))))))

(test ipopt-optimization-7
  "test using objective function using more complex odo-expression"
  (let ((csp (odo:make-csp))
        (x (odo:make-variable 'real :min 0 :max 100 :name :x))
        (y (odo:make-variable 'integer :min 0 :max 1 :name :y))
        (solver))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp (odo:make-constraint (odo:-> (odo:equal y 0)
                                              (odo:linear->= (list 1) (list x) 11))))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) (odo-* (odo-- x 5)
                                          (odo-- x 5)))
    (setf solver (make-csp-solver csp :numeric-solver :ipopt
                                  :search-method :branch-and-bound))
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :y)) 0))
      (is-true (odo:assigned-p (odo:state-space-get sol :x)))
      (is-true (< (abs (- (odo:assigned-value (odo:state-space-get sol :x))
                          11))
                  0.000001d0)))

    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-p (odo:state-space-get sol :y)))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :y)) 1))
      (is-true (odo:assigned-p (odo:state-space-get sol :x)))
      (is-true (< (abs (- (odo:assigned-value (odo:state-space-get sol :x))
                          5))
                  0.000001d0)))))
