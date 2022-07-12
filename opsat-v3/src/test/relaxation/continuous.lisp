(uiop:define-package #:opsat-v3/test/relaxation/continuous
    (:use #:cl
          #:odo
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs))

(in-package :opsat-v3/test/relaxation/continuous)

(def-suite :opsat-v3/relaxation/continuous :in :opsat-v3)
(in-suite :opsat-v3/relaxation/continuous)

(defvar *debug*)

(test soft-simple-temporal-solve-reif
  "Test continuous relaxation for odo temporal constraints"
  (let* ((csp (odo:make-csp))
         (solver)
         (x (odo:make-variable 'real :name :x :min 0 :max 1000))
         (y (odo:make-variable 'real :name :y :min 0 :max 1000))
         (z (odo:make-variable 'real :name :z :min 0 :max 1000))
         (r (odo:make-variable 'real :name :r :min 0 :max 1000))
         (b (odo:make-variable 'boolean :name :b))
         (c1 (odo:make-constraint 'half-reif
                              :antecedent
                              (odo:make-constraint 'boolean
                                               :variable b)
                              :consequent
                              (odo:make-constraint 'odo:soft-simple-temporal
                                               :name :c1
                                               :from-event x
                                               :to-event z
                                               :lower-bound 10
                                               :upper-bound 15
                                               :upper-bound-slack-var r)))
         (c2 (odo:make-constraint 'odo:simple-temporal
                              :name :c2
                              :from-event x
                              :to-event y
                              :lower-bound 10
                              :upper-bound 100))
         (c3 (odo:make-constraint 'odo:simple-temporal
                              :name :c3
                              :from-event y
                              :to-event z
                              :lower-bound 10
                              :upper-bound 100)))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) (e+ x y z (e* 10 r)))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:state-space-add! csp r)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp c3)
    (setf solver (make-csp-solver csp
                                  :search-method :a-star))

    (setf *debug* solver)
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (null (odo:assigned-value (odo:state-space-get sol :b))))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :x)) 0))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :y)) 10))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :z)) 20))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :r)) 0)))

    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (odo:assigned-value (odo:state-space-get sol :b)))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :x)) 0))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :y)) 10))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :z)) 20))
      (is-true (= (odo:assigned-value (odo:state-space-get sol :r)) 5)))))

(test soft-simple-temporal-solve-0
  "Test continuous relaxation for odo temporal constraints"
  (let* ((csp (odo:make-csp))
         (solver)
         (x (odo:make-variable 'real :name :x))
         (y (odo:make-variable 'real :name :y))
         (z (odo:make-variable 'real :name :z))
         (r (odo:make-variable 'real :name :r))
         (c1 (odo:make-constraint 'odo:soft-simple-temporal
                              :name :c1
                              :from-event x
                              :to-event z
                              :lower-bound 10
                              :upper-bound 15
                              :upper-bound-slack-var r))
         (c2 (odo:make-constraint 'odo:simple-temporal
                              :name :c2
                              :from-event x
                              :to-event y
                              :lower-bound 10
                              :upper-bound 100))
         (c3 (odo:make-constraint 'odo:simple-temporal
                              :name :c3
                              :from-event y
                              :to-event z
                              :lower-bound 10
                              :upper-bound 100))
         (added nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:state-space-add! csp r)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp c3)
    (setf solver (make-csp-solver csp
                                  :search-method :a-star
                                  :model-modification-callback
                                  (lambda (ss bound)
                                    (declare (ignore bound))
                                    (setf added t)
                                    (odo:add-constraint! ss (odo:make-constraint 'linear-lt
                                                                         :variables (list r)
                                                                         :coeffs (list 1)
                                                                         :value 5)))))
    (setf *debug* solver)
    (let ((sol (next-solution solver)))
      (is-true added)
      (is-true (null sol)))))

(test soft-simple-temporal-solve-1
  "Test continuous relaxation for odo temporal constraints"
  (let* ((csp (odo:make-csp))
         (solver)
         (x (odo:make-variable 'real :name :x))
         (y (odo:make-variable 'real :name :y))
         (z (odo:make-variable 'real :name :z))
         ;; notice that r needs to be bounded reasonably,
         ;; otherwise optimization will exceed max iterations.
         (r (odo:make-variable 'real :name :r :min 0 :max 100))
         (c1 (odo:make-constraint 'odo:soft-simple-temporal
                              :name :c1
                              :from-event x
                              :to-event z
                              :lower-bound 10
                              :upper-bound 15))
         (c2 (odo:make-constraint 'odo:soft-simple-temporal
                              :name :c2
                              :from-event x
                              :to-event y
                              :lower-bound 10
                              :upper-bound 100
                              :lower-bound-slack-var r))
         (c3 (odo:make-constraint 'odo:simple-temporal
                              :name :c3
                              :from-event y
                              :to-event z
                              :lower-bound 10
                              :upper-bound 100)))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) r)
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:state-space-add! csp r)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp c3)
    (setf solver (make-csp-solver csp
                                  :search-method :a-star))
    (setf *debug* solver)
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (= 5 (odo:assigned-value (odo:state-space-get sol :r)))))))

(test soft-simple-temporal-solve-2
  "Test continuous relaxation for odo temporal constraints"
  (let* ((csp (odo:make-csp))
         (solver)
         (x (odo:make-variable 'real :name :x :min 0 :max 100))
         (y (odo:make-variable 'real :name :y :min 0 :max 100))
         (z (odo:make-variable 'real :name :z :min 0 :max 100))
         (r (odo:make-variable 'real :name :r :min 0 :max 100))
         (c1 (odo:make-constraint 'odo:soft-simple-temporal
                              :name :c1
                              :from-event x
                              :to-event z
                              :lower-bound 10
                              :upper-bound 15))
         (c2 (odo:make-constraint 'odo:soft-simple-temporal
                              :name :c2
                              :from-event x
                              :to-event y
                              :lower-bound 10
                              :upper-bound 100
                              :lower-bound-slack-var r))
         (c3 (odo:make-constraint 'odo:simple-temporal
                              :name :c3
                              :from-event y
                              :to-event z
                              :lower-bound 10
                              :upper-bound 100)))
    (setf (odo:objective-goal csp) :minimize)
    (setf (odo:objective-function csp) (e+ x y z (e* 10 r)))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:state-space-add! csp r)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp c3)
    (setf solver (make-csp-solver csp
                                  :search-method :a-star
                                  :output-variables (list x y z)))
    (setf *debug* solver)
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (= 5 (odo:min-val (odo:state-space-get sol :r))))
      (is-true (< (abs (odo:assigned-value (odo:state-space-get sol :x)))
                  0.000001))
      (is-true (< (abs (- 5 (odo:assigned-value (odo:state-space-get sol :y))))
                  0.000001))
      (is-true (< (abs (- 15 (odo:assigned-value (odo:state-space-get sol :z))))
                  0.000001)))))

(test continuous-relaxation
  "Test continuous relaxation for odo temporal constraints"
  (let* ((csp (odo:make-csp))
         (solver)
         (x (odo:make-variable 'real :name :x))
         (y (odo:make-variable 'real :name :y))
         (z (odo:make-variable 'real :name :z))
         (c1 (odo:make-constraint 'odo:simple-temporal
                              :name :c1
                              :from-event x
                              :to-event z
                              :lower-bound 10
                              :upper-bound 15))
         (c2 (odo:make-constraint 'odo:simple-temporal
                              :name :c2
                              :from-event x
                              :to-event y
                              :lower-bound 10
                              :upper-bound 100))
         (done nil))
    (odo:state-space-add! csp x)
    (odo:state-space-add! csp y)
    (odo:state-space-add! csp z)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp (odo:make-constraint 'odo:simple-temporal
                                          :name :c3
                                          :from-event y
                                          :to-event z
                                          :lower-bound 10
                                          :upper-bound 100))
    (setf solver (make-csp-solver csp
                                  :search-method :a-star
                                  :inconsistency-callback
                                  (lambda (ss conflict)
                                    (unless done
                                      (setf done t)
                                      (let ((r1 (odo:make-variable 'real
                                                               :name (format nil "relax-ub-~a" c1)
                                                               :min 0
                                                               :max 100))
                                            (r2 (odo:make-variable 'real
                                                               :name (format nil "relax-lb-~a" c2)
                                                               :min 0
                                                               :max 100)))
                                        (remove-constraint! ss c1)
                                        (remove-constraint! ss c2)
                                        (odo:state-space-add! ss r1)
                                        (odo:state-space-add! ss r2)
                                        (odo:add-constraint! ss (odo:make-constraint 'odo:soft-simple-temporal
                                                                             :name :c1
                                                                             :from-event x
                                                                             :to-event z
                                                                             :lower-bound 10
                                                                             :upper-bound 15
                                                                             :upper-bound-slack-var r1))
                                        (odo:add-constraint! ss (odo:make-constraint 'odo:soft-simple-temporal
                                                                             :name :c2
                                                                             :from-event x
                                                                             :to-event y
                                                                             :lower-bound 10
                                                                             :upper-bound 100
                                                                             :lower-bound-slack-var r2))
                                        ;; TODO: commented out code does not work because the variables are not immediately added to state space.
                                        ;; (case (odo:objective-goal ss)
                                        ;;   (:satisfy
                                        ;;    ;; objective function
                                        ;;    (setf (odo:objective-function ss)
                                        ;;          (e+ r1
                                        ;;              (odo:state-space-get ss (format nil "relax-lb-~a" c2))))
                                        ;;    (setf (odo:objective-goal ss) :minimize))
                                        ;;   (:minimize
                                        ;;    ;; objective function
                                        ;;    (setf (odo:objective-function ss)
                                        ;;          (e+ r1 (odo:state-space-get ss (format nil "relax-lb-~a" c2))
                                        ;;              (odo:objective-function ss))))
                                        ;;   (:maximize
                                        ;;    ;; objective function
                                        ;;    (setf (odo:objective-function ss)
                                        ;;          (e+ (- r1)
                                        ;;              (- (odo:state-space-get ss (format nil "relax-lb-~a" c2)))
                                        ;;              (odo:objective-function ss)))))
                                        (case (odo:objective-goal ss)
                                          (:satisfy
                                           ;; objective function
                                           (setf (odo:objective-function ss)
                                                 (e+ (e* 2 r1) r2))
                                           (setf (odo:objective-goal ss) :minimize))
                                          (:minimize
                                           ;; objective function
                                           (setf (odo:objective-function ss)
                                                 (e+ r1 r2
                                                     (odo:objective-function ss))))
                                          (:maximize
                                           ;; objective function
                                           (setf (odo:objective-function ss)
                                                 (e+ (- r1)
                                                     (- r2)
                                                     (odo:objective-function ss))))))))))
    (setf *debug* solver)
    (let ((sol (next-solution solver)))
      (is-true (not (null sol)))
      (is-true (< (abs (- 5 (odo:assigned-value (odo:state-space-get sol (format nil "relax-lb-~a" c2)))))
                  0.000001))
      (is-true (< (abs (odo:assigned-value (odo:state-space-get sol (format nil "relax-ub-~a" c1))))
                  0.000001)))))
