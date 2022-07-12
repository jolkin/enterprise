(uiop:define-package #:opsat-v3/test/objectives/attribute
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/objectives/attribute)

(def-suite :opsat-v3/objectives/attribute :in :opsat-v3)
(in-suite :opsat-v3/objectives/attribute)

(test attribute-objective-function
  "Test branch & bound attribute functions"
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
          (odo:make-attribute-objective-function
           :attribute-values-alist `((,x (1 . 1) (2 . 2) (3 . 3) (4 . 2) (5 . 1)))))
    (setf (odo:objective-goal csp) :maximize)
    (setf solver (make-csp-solver csp))
    (is-true (setf solution (optimal-solution solver)))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :y))))))

(test attribute-objective-function-2
  "Test branch & bound attribute functions"
  (let ((csp (odo:make-csp))
        (solver)
        (solution)
        (x (odo:make-variable '(member a b c d) :name :x))
        (y (odo:make-variable '(member a b c d) :name :y)))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:equal x y)))
    (setf (odo:objective-function csp)
          (odo:make-attribute-objective-function
           :attribute-values-alist `((,x (a . 1) (b . 10) (c . 3) (d . 2)))))
    (setf (odo:objective-goal csp) :maximize)
    (setf solver (make-csp-solver csp))
    (is-true (setf solution (optimal-solution solver)))
    (is (equal 'b (odo:assigned-value (odo:state-space-get solution :x))))
    (is (equal 'b (odo:assigned-value (odo:state-space-get solution :y))))))
