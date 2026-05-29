(uiop:define-package #:opsat-v3/test/relaxation/discrete
    (:use #:cl
          #:odo
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs))

(in-package :opsat-v3/test/relaxation/discrete)

(def-suite :opsat-v3/relaxation/discrete :in :opsat-v3)
(in-suite :opsat-v3/relaxation/discrete)

(defvar *debug*)

(test relaxation-le
  "Test remove-constraint! works with linear-le."
  (let* ((csp (odo:make-csp))
         (x (odo:make-variable '(real 0 100) :name :x))
         (y (odo:make-variable '(real 0 100) :name :y))
         (z (odo:make-variable '(real 0 100) :name :z))
         (c (odo:make-constraint 'linear-le
                             :name :relaxed
                             :variables (list x z)
                             :coeffs (list -1.0 1.0)
                             :value 15.0))
         (removed nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:add-constraint! csp (odo:make-constraint 'linear-le
                                          :variables (list x y)
                                          :coeffs (list 1 -1)
                                          :value -10))
    (odo:add-constraint! csp (odo:make-constraint 'linear-le
                                          :variables (list y z)
                                          :coeffs (list 1 -1)
                                          :value -10))
    (odo:add-constraint! csp c)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :for solver := (make-csp-solver (copy-csp csp)
                                       :search-method method
                                       :inconsistency-callback
                                       (lambda (ss conflict)
                                         (unless removed
                                           (remove-constraint! ss c)
                                           (setf removed t))))
       :do (setf *debug* solver)
       (let ((sol (next-solution solver)))
         (is-true (not (null sol)))
         (is-true removed))
       (setf removed nil))))

(test relaxation-itc
  "Test remove-constraint! works with itc"
  (let* ((csp (odo:make-csp))
         (x (odo:make-variable 'real :name :x))
         (y (odo:make-variable 'real :name :y))
         (z (odo:make-variable 'real :name :z))
         (c (odo:make-constraint 'odo:simple-temporal
                             :from-event x
                             :to-event z
                             :lower-bound 10
                             :upper-bound 15))
         (removed nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:add-constraint! csp (odo:make-constraint 'odo:simple-temporal
                                          :from-event x
                                          :to-event y
                                          :lower-bound 10
                                          :upper-bound 100))
    (odo:add-constraint! csp (odo:make-constraint 'odo:simple-temporal
                                          :from-event y
                                          :to-event z
                                          :lower-bound 10
                                          :upper-bound 100))
    (odo:add-constraint! csp c)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :for solver := (make-csp-solver (copy-csp csp)
                                       :search-method method
                                       :inconsistency-callback
                                       (lambda (ss conflict)
                                         (unless removed
                                           (remove-constraint! ss c)
                                           (setf removed t))))
       :do (setf *debug* solver)
       (let ((sol (next-solution solver)))
         (is-true (not (null sol)))
         (is-true removed))
       (setf removed nil))))

(test conflict-extraction-itc
  "Test conflict extraction with itc"
  (let* ((csp (odo:make-csp))
         (x (odo:make-variable 'real :name :x))
         (y (odo:make-variable 'real :name :y))
         (z (odo:make-variable 'real :name :z))
         (c (odo:make-constraint 'odo:simple-temporal
                             :name :c1
                             :from-event x
                             :to-event z
                             :lower-bound 10
                             :upper-bound 15))
         (removed nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:add-constraint! csp (odo:make-constraint 'odo:simple-temporal
                                          :name :c2
                                          :from-event x
                                          :to-event y
                                          :lower-bound 10
                                          :upper-bound 100))
    (odo:add-constraint! csp (odo:make-constraint 'odo:simple-temporal
                                          :name :c3
                                          :from-event y
                                          :to-event z
                                          :lower-bound 10
                                          :upper-bound 100))
    (odo:add-constraint! csp c)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :for solver := (make-csp-solver (copy-csp csp)
                                       :search-method method
                                       :inconsistency-callback
                                       (lambda (ss conflict)
                                         (unless removed
                                           (is-true (= (length conflict) 4))
                                           (remove-constraint! ss c)
                                           (setf removed t))))
       :do (setf *debug* solver)
       (let ((sol (next-solution solver)))
         (is-true (not (null sol)))
         (is-true removed))
       (setf removed nil))))

(test relaxation-as-choices-itc
  "Test encoding relaxation as choices."
  ;; TODO: checking T,T,T takes forever
  (let* ((csp (odo:make-csp))
         (x (odo:make-variable 'real :name :x))
         (y (odo:make-variable 'real :name :y))
         (z (odo:make-variable 'real :name :z))
         (r1 (odo:make-variable 'boolean :name :r1))
         (r2 (odo:make-variable 'boolean :name :r2))
         (r3 (odo:make-variable 'boolean :name :r3)))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:state-space-add! csp r1)
    (odo:state-space-add! csp r2)
    (odo:state-space-add! csp r3)
    (odo:add-constraint! csp (odo:make-constraint
                          'half-reif
                          :antecedent
                          (odo:make-constraint 'boolean
                                           :variable r1)
                          :consequent (odo:make-constraint 'odo:simple-temporal
                                                       :name :c1
                                                       :from-event x
                                                       :to-event z
                                                       :lower-bound 10
                                                       :upper-bound 15)))
    (odo:add-constraint! csp (odo:make-constraint
                          'half-reif
                          :antecedent
                          (odo:make-constraint 'boolean
                                           :variable r2)
                          :consequent (odo:make-constraint 'odo:simple-temporal
                                                       :name :c2
                                                       :from-event x
                                                       :to-event y
                                                       :lower-bound 10
                                                       :upper-bound 100)))
    (odo:add-constraint! csp (odo:make-constraint
                          'half-reif
                          :antecedent
                          (odo:make-constraint 'boolean
                                           :variable r3)
                          :consequent (odo:make-constraint 'odo:simple-temporal
                                                       :name :c3
                                                       :from-event y
                                                       :to-event z
                                                       :lower-bound 10
                                                       :upper-bound 100)))
    (loop :for method :in (list :a-star :depth-first)
       :for solver := (make-csp-solver (copy-csp csp)
                                       :search-method method)
       :do (loop :with idx := 0
              :for sol := (next-solution solver)
              :until (null sol)
              :do
              (is-true (or (eql (odo:assigned-value (odo:state-space-get sol :r1)) nil)
                           (eql (odo:assigned-value (odo:state-space-get sol :r2)) nil)
                           (eql (odo:assigned-value (odo:state-space-get sol :r3)) nil)))
              (setf idx (+ 1 idx))
              :finally (is-true (= idx 7))))))
