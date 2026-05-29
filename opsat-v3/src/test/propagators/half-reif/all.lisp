(uiop:define-package #:opsat-v3/test/propagators/half-reif/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/half-reif/all)

(def-suite :opsat-v3/propagators/half-reif :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/half-reif)

(always-recompile)

(define-propagator-tests half-reif :value)

;; (test element-value-test-1
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 2 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'real :min 0 :max 10 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 'z))
;;     (odo:add-constraint! csp (odo:make-constraint
;;                           'half-reif
;;                           :antecedent (make-predicate 'equality
;;                                                       :left (odo:state-space-get csp 'x)
;;                                                       :right 1)
;;                           :consequent (make-predicate 'element
;;                                                       :elements '(1.0 5.0 7.0)
;;                                                       :index (odo:state-space-get csp 'z)
;;                                                       :value (odo:state-space-get csp 'y))))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (first (split-on-variable cs (odo:state-space-get cs 'x) :min))))
;;     (is (= (odo:assigned-value (odo:state-space-get cs 'y)) 7.0))
;;     (is-false wipeout-p)))

;; (test linear-bound-eq-test-1
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 2 :name 'y))
;;     (odo:add-constraint! csp (odo:make-constraint
;;                           'half-reif
;;                           :antecedent (make-predicate 'equality
;;                                                       :left (odo:state-space-get csp 'x)
;;                                                       :right 1)
;;                           :consequent (make-predicate 'linear-eq
;;                                                       :coeffs '(1)
;;                                                       :variables (list (odo:state-space-get csp 'y))
;;                                                       :value 1)))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (is (= (odo:assigned-value (odo:state-space-get cs 'y)) 1))
;;     (is-false wipeout-p)))

;; (test linear-bound-ne-test-1
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 2 :name 'y))
;;     (odo:add-constraint! csp (odo:make-constraint
;;                           'half-reif
;;                           :antecedent (make-predicate 'equality
;;                                                       :left (odo:state-space-get csp 'x)
;;                                                       :right 1)
;;                           :consequent (make-predicate 'linear-ne
;;                                                       :coeffs '(1)
;;                                                       :variables (list (odo:state-space-get csp 'y))
;;                                                       :value 1)))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (is (= (odo:assigned-value (odo:state-space-get cs 'y)) 2))
;;     (is-false wipeout-p)))

;; (test circuit-value-test-1
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'g))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 0 :name 'z))
;;     (odo:add-constraint! csp (odo:make-constraint
;;                           'half-reif
;;                           :antecedent (make-predicate 'equality
;;                                                       :left (odo:state-space-get csp 'g)
;;                                                       :right 1)
;;                           :consequent (make-predicate 'odo:circuit
;;                                                       :variables (list (odo:state-space-get csp 'x)
;;                                                                        (odo:state-space-get csp 'y)
;;                                                                        (odo:state-space-get csp 'z)))))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;   (is-false wipeout-p)))

;; (test circuit-value-test-2
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'g))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 0 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 'z))
;;     (odo:add-constraint! csp (odo:make-constraint
;;                           'half-reif
;;                           :antecedent (make-predicate 'equality
;;                                                       :left (odo:state-space-get csp 'g)
;;                                                       :right 2)
;;                           :consequent (make-predicate 'odo:circuit
;;                                                       :variables (list (odo:state-space-get csp 'x)
;;                                                                        (odo:state-space-get csp 'y)
;;                                                                        (odo:state-space-get csp 'z)))))
;;     (multiple-value-setq (scs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;   (is-false wipeout-p)))

;; (test subcircuit-value-test-1
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'g))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 0 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 'z))
;;     (odo:add-constraint! csp (odo:make-constraint
;;                           'half-reif
;;                           :antecedent (make-predicate 'equality
;;                                                       :left (odo:state-space-get csp 'g)
;;                                                       :right 1)
;;                           :consequent (make-predicate 'odo:subcircuit
;;                                                       :variables (list (odo:state-space-get csp 'x)
;;                                                                        (odo:state-space-get csp 'y)
;;                                                                        (odo:state-space-get csp 'z)))))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;   (is-false wipeout-p)))

;; (test subcircuit-value-test-2
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'g))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'z))
;;     (odo:add-constraint! csp (odo:make-constraint
;;                           'half-reif
;;                           :antecedent (make-predicate 'equality
;;                                                       :left (odo:state-space-get csp 'g)
;;                                                       :right 1)
;;                           :consequent (make-predicate 'odo:subcircuit
;;                                                       :variables (list (odo:state-space-get csp 'x)
;;                                                                        (odo:state-space-get csp 'y)
;;                                                                        (odo:state-space-get csp 'z)))))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;   (is-true wipeout-p)))

;; (test subcircuit-value-test-3
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'g))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'z))
;;     (odo:add-constraint! csp (odo:make-constraint
;;                           'half-reif
;;                           :antecedent (make-predicate 'equality
;;                                                       :left (odo:state-space-get csp 'g)
;;                                                       :right 2)
;;                           :consequent (make-predicate 'odo:subcircuit
;;                                                       :variables (list (odo:state-space-get csp 'x)
;;                                                                        (odo:state-space-get csp 'y)
;;                                                                        (odo:state-space-get csp 'z)))))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;   (is-false wipeout-p)))
