(uiop:define-package #:opsat-v3/test/propagators/itc/all
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs
          #:opsat-v3/test/framework)
  (:import-from #:odo))

(in-package :opsat-v3/test/propagators/itc/all)

(def-suite :opsat-v3/propagators/itc :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/itc)

(defvar *debug*)

(def-test itc-test-1 ()
  (let ((csp (odo:make-csp))
        (solver)
        (e1 (odo:make-variable '(real 0 20) :name :e1))
        (e2 (odo:make-variable '(real 0 20) :name :e2)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:simple-temporal e1 e2
                                                       :lower-bound 6 :upper-bound 8)))
    (is-true (next-solution (make-csp-solver csp
                                             :numeric-solver nil)))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:simple-temporal e1 e2
                                                       :lower-bound 3
                                                       :upper-bound 20)))
    (setf solver (make-csp-solver csp
                                  :numeric-solver nil))
    (setf *debug* solver)
    (is-true (next-solution solver))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:simple-temporal e1 e2
                                                       :lower-bound 10
                                                       :upper-bound 15)))
    (is-false (next-solution (make-csp-solver csp
                                              :numeric-solver nil)))))

(def-test itc-test-2 ()
  (let ((csp (odo:make-csp))
        (solver)
        (e1 (odo:make-variable '(real 0 20) :name :e1))
        (e2 (odo:make-variable '(real 0 20) :name :e2))
        (b (odo:make-variable 'boolean :name :b)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp b)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:simple-temporal e1 e2
                                                       :lower-bound 6
                                                       :upper-bound 8)))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:-> b (odo:ge e1 15))))
    (setf solver (make-csp-solver csp
                                  :search-method :depth-first
                                  :numeric-solver nil))
    (let ((sol (next-solution solver)))
      (is-true sol)
      (is-false (odo:assigned-value (odo:state-space-get sol :b))))
    (is-false (next-solution solver))))

(def-test itc-test-3 ()
  (let ((csp (odo:make-csp))
        (solver)
        (e1 (odo:make-variable '(real 0 20) :name :e1))
        (e2 (odo:make-variable '(real 0 20) :name :e2))
        (b (odo:make-variable 'boolean :name :b)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp b)
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:simple-temporal e1 e2
                                                       :lower-bound 6
                                                       :upper-bound 8)))
    (odo:add-constraint! csp
                     (odo:make-constraint (odo:-> b (odo:simple-temporal e1 e2 :lower-bound 10 :upper-bound 15))))
    (setf solver (make-csp-solver csp
                                  :search-method :depth-first
                                  :numeric-solver nil))
    (let ((sol (next-solution solver)))
      (is-true sol)
      (is-false (odo:assigned-value (odo:state-space-get sol :b))))
    (is-false (next-solution solver))))

(always-recompile)

(define-tests itc :test-category "propagators")
