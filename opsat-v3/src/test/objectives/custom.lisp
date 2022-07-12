(uiop:define-package #:opsat-v3/test/objectives/custom
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/objectives/custom)

(def-suite :opsat-v3/objectives/custom :in :opsat-v3)
(in-suite :opsat-v3/objectives/custom)

(test custom-objective-function
  "Test branch & bound custom functions"
  (let ((csp (odo:make-csp))
        (solver)
        (solution)
        (x (odo:make-variable '(integer 1 5) :name :x))
        (y (odo:make-variable '(integer 1 5) :name :y)))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:equal x y)))
    (setf (odo:objective-function csp)
          (lambda (csp)
            (let ((x (odo:state-space-get csp :x)))
              (if (odo:in-domain-p x 3)
                  0
                  (iter
                    (for (values lb ub) :in-ranges (odo:state-space-get csp :x))
                    (minimize (abs (- lb 3)))
                    (minimize (abs (- ub 3))))))))
    (setf (odo:objective-goal csp) :minimize)
    (setf solver (make-csp-solver csp))
    (is-true (setf solution (optimal-solution solver)))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :y))))))

(test custom-objective-function-2
  "Test branch & bound custom functions"
  (let ((csp (odo:make-csp))
        (solver)
        (solution)
        (x (odo:make-variable '(integer 1 5) :name :x))
        (y (odo:make-variable '(integer 1 5) :name :y)))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:equal x y)))
    (setf (odo:objective-function csp)
          (lambda (csp)
            (let ((x (odo:state-space-get csp :x)))
              (abs (- (odo:assigned-value x) 3)))))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:annotation csp :bounding-function)
          (lambda (csp)
            (let ((x (odo:state-space-get csp :x)))
              (if (odo:in-domain-p x 3)
                  0
                  (iter
                    (for (values lb ub) :in-ranges (odo:state-space-get csp :x))
                    (minimize (abs (- lb 3)))
                    (minimize (abs (- ub 3))))))))
    (setf solver (make-csp-solver csp))
    (is-true (setf solution (optimal-solution solver)))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :y))))))
