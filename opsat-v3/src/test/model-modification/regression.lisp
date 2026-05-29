(uiop:define-package #:opsat-v3/test/model-modification/regression
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/model-modification/regression)

(def-suite :opsat-v3/model-modification/regression :in :opsat-v3)
(in-suite :opsat-v3/model-modification/regression)

(defvar *debug*)

(test issue-63-ensure-propagation-run
  "Fix bug where when a new constraint is added, propagation is not run. The
propagation only runs for the other branches where constraints are added through
new-data-head."
  (let* ((csp (odo:make-csp))
         (solver)
         (x (odo:make-variable '(real 0 100) :name :x))
         (y (odo:make-variable '(real 0 100) :name :y))
         (z (odo:make-variable '(real 0 100) :name :z))
         ;; upper bound 15
         (c (odo:make-constraint (odo:linear-<= (list -1.0 1.0) (list x z) 15.0)))
         (added nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:add-constraint! csp (odo:make-constraint (odo:linear-<= (list 1 -1) (list x y) -10)))
    (odo:add-constraint! csp (odo:make-constraint (odo:linear-<= (list 1 -1) (list y z) -10)))
    (odo:add-constraint! csp (odo:make-constraint (odo:linear-<= (list 1 -1) (list x z) -10)))
    (setf solver (make-csp-solver csp
                                  :search-method :a-star
                                  :model-modification-callback
                                  (lambda (ss utility)
                                    (declare (ignore utility))
                                    (unless added
                                      (odo:add-constraint! ss c)
                                      (setf added t)))
                                  :numeric-solver nil))
    (setf *debug* solver)
    (let ((sol (next-solution solver)))
      (is-true (null sol)))))

(test issue-64-add-itc-constraint
  "Fix bug where simple temporal constraints cannot be added during
modification callback."
  (let* ((csp (odo:make-csp))
         (solver)
         (x (odo:make-variable 'real :name :x))
         (y (odo:make-variable 'real :name :y))
         (z (odo:make-variable 'real :name :z))
         (c (odo:make-constraint (odo:simple-temporal x z :lower-bound 10 :upper-bound 15))))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:add-constraint! csp (odo:make-constraint (odo:simple-temporal x y :lower-bound 10 :upper-bound 100)))
    (odo:add-constraint! csp (odo:make-constraint (odo:simple-temporal y z :lower-bound 10 :upper-bound 100)))
    (odo:add-constraint! csp (odo:make-constraint (odo:simple-temporal x z :lower-bound 10 :upper-bound 100)))
    (setf solver (make-csp-solver csp
                                  :search-method :a-star
                                  :model-modification-callback
                                  (lambda (ss utility)
                                    (declare (ignore utility))
                                    (odo:add-constraint! ss c))
                                  :numeric-solver nil))
    (setf *debug* solver)
    (let ((sol (next-solution solver)))
      (is-true (null sol)))))

(test model-modification-fails-constraint
  "Test whether adding a false constraint to the CSP during model
modification callback would fail the CSP."
  (let* ((csp (odo:make-csp))
         (solver)
         (x (odo:make-variable 'boolean :name :x))
         (y (odo:make-variable 'boolean :name :y))
         (c (odo:make-constraint (odo:or)))
         (added nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (setf solver (make-csp-solver csp
                                  :search-method :a-star
                                  :model-modification-callback
                                  (lambda (ss utility)
                                    (declare (ignore utility))
                                    (unless added
                                      (odo:add-constraint! ss c)
                                      (setf added t)))
                                  :numeric-solver nil))
    (setf *debug* solver)
    (let ((sol (next-solution solver)))
      (is-true (null sol)))))

(test model-modification-fails-variable
  "Test whether adding a false constraint to the CSP during model
modification callback would fail the CSP."
  (let* ((csp (odo:make-csp))
         (solver)
         (x (odo:make-variable 'boolean :name :x))
         (y (odo:make-variable 'boolean :name :y))
         (c1 (odo:make-constraint x))
         (c2 (odo:make-constraint (odo:not x)))
         (added nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:add-constraint! csp c1)
    (setf solver (make-csp-solver csp
                                  :search-method :a-star
                                  :model-modification-callback
                                  (lambda (ss utility)
                                    (declare (ignore utility))
                                    (unless added
                                      (odo:add-constraint! ss c2)
                                      (setf added t)))
                                  :numeric-solver nil))
    (setf *debug* solver)
    (let ((sol (next-solution solver)))
      (is-true (null sol)))))
