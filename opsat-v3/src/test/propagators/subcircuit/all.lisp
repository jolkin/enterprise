(uiop:define-package #:opsat-v3/test/propagators/subcircuit/all
    (:use #:cl
          #:fiveam
          #:opsat-v3/test/propagators/framework))

(in-package #:opsat-v3/test/propagators/subcircuit/all)

(def-suite :opsat-v3/propagators/subcircuit :in :opsat-v3/propagators)
(in-suite :opsat-v3/propagators/subcircuit)

(always-recompile)

(define-propagator-tests subcircuit :value)

;; (test subcircuit-check-test-1
;;   "check to be right: [(1),(2),(0)]"
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 0 :name 'z))
;;     (odo:add-constraint! csp (odo:make-constraint 'odo:subcircuit
;;                                           :variables (list (odo:state-space-get csp 'x)
;;                                                            (odo:state-space-get csp 'y)
;;                                                            (odo:state-space-get csp 'z))))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (is-false wipeout-p)))


;; (test subcircuit-check-test-2
;;   "check to be right: [(1),(0),(2)]"
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 0 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 'z))
;;     (odo:add-constraint! csp (odo:make-constraint 'odo:subcircuit
;;                                           :variables (list (odo:state-space-get csp 'x)
;;                                                            (odo:state-space-get csp 'y)
;;                                                            (odo:state-space-get csp 'z))))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (is-false wipeout-p)))

;; (test subcircuit-check-test-3
;;   "check to be right: [(0),(1),(2)]"
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 0 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 'z))
;;     (odo:add-constraint! csp (odo:make-constraint 'odo:subcircuit
;;                                           :variables (list (odo:state-space-get csp 'x)
;;                                                            (odo:state-space-get csp 'y)
;;                                                            (odo:state-space-get csp 'z))))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (is-false wipeout-p)))


;; (test subcircuit-check-test-4
;;   "check to be right: [(1),(0),(3),(2)]"
;;   (let ((csp (odo:make-csp))
;;         (cs nil)
;;         (wipeout-p nil))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 1 :max 1 :name 'x))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 0 :max 0 :name 'y))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 3 :max 3 :name 'z))
;;     (odo:state-space-add! csp (odo:make-variable 'integer :min 2 :max 2 :name 't))
;;     (odo:add-constraint! csp (odo:make-constraint 'odo:subcircuit
;;                                           :variables (list (odo:state-space-get csp 'x)
;;                                                            (odo:state-space-get csp 'y)
;;                                                            (odo:state-space-get csp 'z)
;;                                                            (odo:state-space-get csp 't))))
;;     (multiple-value-setq (cs wipeout-p)
;;       (propagate! (make-constraint-system-from-csp csp)))
;;     (is-true wipeout-p)))
