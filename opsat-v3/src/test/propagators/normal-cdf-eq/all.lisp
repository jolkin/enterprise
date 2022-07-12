(uiop:define-package #:opsat-v3/test/propagators/normal-cdf-eq/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/normal-cdf-eq/all)

(def-suite :opsat-v3/propagators/normal-cdf-eq :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/normal-cdf-eq)

(always-recompile)

(define-propagator-tests normal-cdf-eq :value)


;; (test normal-cdf-eq-value-test-1
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'real :min 0 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'real :min 3 :max 3 :name 'y))
;;     (odo:add-constraint! csp (odo:make-constraint 'normal-cdf-eq
;;                                           :right (odo:state-space-get csp 'x)
;;                                           :variable (odo:state-space-get csp 'y)
;;                                           :mu 3
;;                                           :sigma 1))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (is (= (odo:min-val (odo:state-space-get cs 'x)) 0.5))
;;     (is (= (odo:max-val (odo:state-space-get cs 'x)) 0.5))
;;     (is-false wipeout-p)))

;; (test normal-cdf-eq-value-test-2
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'real :min 0 :max 5 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'real :min .5 :max .5 :name 'y))
;;     (odo:add-constraint! csp (odo:make-constraint 'normal-cdf-eq
;;                                           :mu 1
;;                                           :sigma 1
;;                                           :variable (odo:state-space-get csp 'x)
;;                                           :right (odo:state-space-get csp 'y)))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (is (= (odo:min-val (odo:state-space-get cs 'x)) 1))
;;     (is (= (odo:max-val (odo:state-space-get cs 'x)) 1))
;;     (is-false wipeout-p)))

;; (test normal-cdf-eq-value-test-3
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 5 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 1 :name 'y))
;;     (odo:add-constraint! csp (odo:make-constraint 'normal-cdf-eq
;;                                           :mu 0
;;                                           :sigma 1
;;                                           :variable (odo:state-space-get csp 'x)
;;                                           :right (odo:state-space-get csp 'y)))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (is (= (odo:min-val (odo:state-space-get cs 'x)) 0))
;;     (is (= (odo:max-val (odo:state-space-get cs 'x)) 5))
;;     (is-false wipeout-p)))
