(uiop:define-package #:opsat-v3/test/search/bb
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/search/bb)

(def-suite :opsat-v3/search/bb :in :opsat-v3)
(in-suite :opsat-v3/search/bb)

(defvar *debug*)

(def-test bb-solution-test ()
  "Test branch & bound anytime solution system"
  (let ((csp (odo:make-csp))
        (solver)
        (solution)
        (x (odo:make-variable (list 'integer 1 3) :name :x
                          :annotations (list :split-rule
                                             #'(lambda (var)
                                                 (loop
                                                    :for ele in (list 1 2 3)
                                                    do (when (odo:in-domain-p var ele)
                                                         ;;(format t "~% x: Return ~A" ele)
                                                         (return (list `(:= ,ele)
                                                                       `(:/= ,ele))))
                                                    finally (return (list `(:= ,(odo:min-val var))
                                                                          `(:/= ,(odo:min-val var)))))))))
        (y (odo:make-variable (list 'integer 1 3) :name :y
                          :annotations (list :split-rule
                                             #'(lambda (var)
                                                 (loop
                                                    :for ele in (list 1 2 3)
                                                    do (when (odo:in-domain-p var ele)
                                                         ;;(format t "~% y: Return ~A" ele)
                                                         (return (list `(:= ,ele)
                                                                       `(:/= ,ele))))
                                                    finally (return (list `(:= ,(odo:min-val var))
                                                                          `(:/= ,(odo:min-val var))))))))))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:equal x y)))
    (setf (odo:objective-function csp) x)
    (setf (odo:objective-goal csp) :maximize)
    (setf solver (make-csp-solver csp))
    (setf *debug* solver)
    (is-true (setf solution (next-solution solver)))
    (is (= 1 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (= 1 (odo:assigned-value (odo:state-space-get solution :y))))
    (is-true (setf solution (next-solution solver)))
    (is (= 2 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (= 2 (odo:assigned-value (odo:state-space-get solution :y))))
    (is-true (setf solution (next-solution solver)))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :y))))
    (is-false (next-solution solver))))

(def-test bb-solution-test/search-options-instance ()
  "Same as bb-solution-test but passes an instance of BRANCH-AND-BOUND to
MAKE-CSP-SOLVER."
  (let ((csp (odo:make-csp))
        (solver)
        (solution)
        (x (odo:make-variable (list 'integer 1 3) :name :x
                          :annotations (list :split-rule
                                             #'(lambda (var)
                                                 (loop
                                                    :for ele in (list 1 2 3)
                                                    do (when (odo:in-domain-p var ele)
                                                         ;;(format t "~% x: Return ~A" ele)
                                                         (return (list `(:= ,ele)
                                                                       `(:/= ,ele))))
                                                    finally (return (list `(:= ,(odo:min-val var))
                                                                          `(:/= ,(odo:min-val var)))))))))
        (y (odo:make-variable (list 'integer 1 3) :name :y
                          :annotations (list :split-rule
                                             #'(lambda (var)
                                                 (loop
                                                    :for ele in (list 1 2 3)
                                                    do (when (odo:in-domain-p var ele)
                                                         ;;(format t "~% y: Return ~A" ele)
                                                         (return (list `(:= ,ele)
                                                                       `(:/= ,ele))))
                                                    finally (return (list `(:= ,(odo:min-val var))
                                                                          `(:/= ,(odo:min-val var))))))))))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:equal x y)))
    (setf (odo:objective-function csp) x)
    (setf (odo:objective-goal csp) :maximize)
    (setf solver (make-csp-solver csp :search-method (make-instance 'branch-and-bound)))
    (setf *debug* solver)
    (is-true (setf solution (next-solution solver)))
    (is (= 1 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (= 1 (odo:assigned-value (odo:state-space-get solution :y))))
    (is-true (setf solution (next-solution solver)))
    (is (= 2 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (= 2 (odo:assigned-value (odo:state-space-get solution :y))))
    (is-true (setf solution (next-solution solver)))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (= 3 (odo:assigned-value (odo:state-space-get solution :y))))
    (is-false (next-solution solver))))

;; Negated Equality Fails
(test eq-value-test
  (let ((csp (odo:make-csp))
        (solver)
        (solution))
    (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 1 :name 'x))
    (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'y))
    (odo:add-constraint! csp (odo:make-constraint (odo:not (odo:equal (odo:state-space-get csp 'y)
                                                              (odo:state-space-get csp 'x)))))
    (setf solver (make-csp-solver csp))
    (is-true (setf solution (next-solution solver)))
    (is (= 0 (odo:assigned-value (odo:state-space-get solution 'x))))))

(test bb-output-variables-1
  (let ((csp (odo:make-csp))
        (solver)
        (solution)
        (x (odo:make-variable '(integer 1 3)
                          :name :x))
        (y (odo:make-variable '(integer 1 3)
                          :name :y))
        (z (odo:make-variable '(integer 1 3)
                          :name :z)))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:equal y z)))
    (setf (odo:objective-function csp) x)
    (setf (odo:objective-goal csp) :maximize)
    (setf solver (make-csp-solver csp
                                  :output-variables '(:x)))
    (setf solution (optimal-solution solver))

    (is (= 3 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (not (odo:assigned-p (odo:state-space-get solution :y))))
    (is (not (odo:assigned-p (odo:state-space-get solution :z))))))

(test bb-output-variables-2
  (let ((csp (odo:make-csp))
        (solver)
        (solution)
        (x (odo:make-variable '(integer 1 3)
                          :name :x))
        (y (odo:make-variable '(integer 1 3)
                          :name :y))
        (z (odo:make-variable '(integer 3 5)
                          :name :z)))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:equal y z)))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:not (odo:equal x y))))
    (setf (odo:objective-function csp) x)
    (setf (odo:objective-goal csp) :maximize)
    (setf solver (make-csp-solver csp
                                  :output-variables '(:x)))
    (setf solution (optimal-solution solver))

    (is (= 2 (odo:assigned-value (odo:state-space-get solution :x))))
    (is (not (odo:assigned-p (odo:state-space-get solution :y))))
    (is (not (odo:assigned-p (odo:state-space-get solution :z))))))
