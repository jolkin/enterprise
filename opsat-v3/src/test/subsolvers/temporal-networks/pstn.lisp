(uiop:define-package #:opsat-v3/test/subsolvers/temporal-networks/pstn
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:anaphora)
  (:import-from #:odo)
  (:import-from #:mtk-utils-infinity
                #:+inf+
                #:+-inf+))

(in-package :opsat-v3/test/subsolvers/temporal-networks/pstn)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; PSTN CHANCE-CONSTRAINED STRONG CONTROLLABILITY TESTS
;;; See rubato/test/public/static.lisp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-suite :opsat-v3/subsolvers/temporal-networks/pstn-sc :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/pstn-sc)

(test probabilistic-duration-plus-wait
  (let ((csp (odo:make-csp))
        (case (odo:make-variable 'member :name :case :members '(a b)))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3)))
    (odo:state-space-add! csp case)
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:simple-temporal e2 e3
                                                   :lower-bound 0 :upper-bound +inf+)))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:simple-temporal e1 e3
                                                   :lower-bound 0 :upper-bound 60)))
    (odo:add-chance-constraint! csp (odo:make-temporal-chance-constraint :failure-probability 0.05))
    (flet ((add-case (c m v)
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:probabilistic-duration
                        e1 e2
                        :distribution (list 'normal :mean m :variance v)))
                   :contingent-p t))))
      (add-case 'a 50 25)           ;; yes SC
      (add-case 'b 50 100))         ;; not SC, variance too wide
    (iter
      (with solver = (make-csp-solver
                      csp
                      :search-method :depth-first
                      :constraint-system-description
                      *temporal-network-solving-constraint-system-description*
                      :temporal-network-solver :pstn-cc-strong-controllability))
      (for solution next (aif (next-solution solver) it (terminate)))
      (collect solution into all-solutions)
      (finally
       (is (= 1 (length all-solutions)))
        (flet ((get-case (sol)
                 (odo:assigned-value (odo:state-space-get sol :case))))
          (is-true (find 'a all-solutions :key #'get-case)))))))

(test two-probabilistic-durations-plus-waits-in-series
  (let ((csp (odo:make-csp))
        (case (odo:make-variable 'member :name :case :members '(a b c)))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3))
        (e4 (odo:make-variable 'real :name :e4 :uncontrollable-p t))
        (e5 (odo:make-variable 'real :name :e5)))
    (odo:state-space-add! csp case)
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp e4)
    (odo:state-space-add! csp e5)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e3
                                           :lower-bound 0 :upper-bound +inf+)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e4 e5
                                           :lower-bound 0 :upper-bound +inf+)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e5
                                               :lower-bound 0 :upper-bound 60)))
    (odo:add-chance-constraint! csp (odo:make-temporal-chance-constraint :failure-probability 0.05))
    (flet ((add-case (c m1 v1 m2 v2)
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:probabilistic-duration
                        e1 e2
                        :distribution (list 'normal :mean m1 :variance v1)))
                   :contingent-p t))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:probabilistic-duration
                        e3 e4
                        :distribution (list 'normal :mean m2 :variance v2)))
                   :contingent-p t))))
      (add-case 'a 15 25 25 25)     ;; yes SC
      (add-case 'b 15 100 25 25)    ;; not SC, variance too wide
      (add-case 'c 15 25 25 100))   ;; not SC, variance too wide
    (iter
      (with solver = (make-csp-solver
                      csp
                      :search-method :depth-first
                      :constraint-system-description
                      *temporal-network-solving-constraint-system-description*
                      :temporal-network-solver :pstn-cc-strong-controllability))
      (for solution next (aif (next-solution solver) it (terminate)))
      (collect solution into all-solutions)
      (finally
        (is (= 1 (length all-solutions)))
        (flet ((get-case (sol)
                 (odo:assigned-value (odo:state-space-get sol :case))))
          (is-true (find 'a all-solutions :key #'get-case)))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; PSTN CHANCE-CONSTRAINED DYNAMIC CONTROLLABILITY TESTS
;;; See rubato/test/public/dynamic.lisp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-suite :opsat-v3/subsolvers/temporal-networks/pstn-dc :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/pstn-dc)

(test dynamic-simple-deadline
  (let ((csp (odo:make-csp))
        (case (odo:make-variable 'member :name :case :members '(a b)))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3)))
    (odo:state-space-add! csp case)
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:simple-temporal e1 e3
                                                   :lower-bound 0 :upper-bound 50)))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:probabilistic-duration
                               e1 e2 :distribution (list 'normal :mean 25 :variance (expt 2.5 2)))
                              :contingent-p t))
    (odo:add-chance-constraint! csp (odo:make-temporal-chance-constraint :failure-probability 0.05))
    (flet ((add-case (c lb ub)
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                           (odo:simple-temporal e2 e3
                                                :lower-bound lb :upper-bound ub))))))
      (add-case 'a 30 35)
      (add-case 'b 15 20))
    (iter
      (with solver = (make-csp-solver
                      csp
                      :search-method :depth-first
                      :constraint-system-description
                      *temporal-network-solving-constraint-system-description*
                      :temporal-network-solver :pstn-cc-dynamic-controllability))
      (for solution next (aif (next-solution solver) it (terminate)))
      (collect solution into all-solutions)
      (finally
       (is (= 1 (length all-solutions)))
       (flet ((get-case (sol)
                (odo:assigned-value (odo:state-space-get sol :case))))
         (is-true (find 'b all-solutions :key #'get-case)))))))

(test dynamic-two-activities-uncontrollable
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t)))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:simple-temporal e3 e2
                                                   :lower-bound 1 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:probabilistic-duration
                               e1 e2 :distribution (list 'normal :mean 5.5 :variance (expt 2.25 2)))
                              :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:probabilistic-duration
                               e1 e3 :distribution (list 'normal :mean 4.5 :variance (expt 1.75 2)))
                              :contingent-p t))
    (odo:add-chance-constraint! csp (odo:make-temporal-chance-constraint :failure-probability 0.05))
    (let ((solver (make-csp-solver
                   csp
                   :search-method :depth-first
                   :constraint-system-description
                   *temporal-network-solving-constraint-system-description*
                   :temporal-network-solver :pstn-cc-dynamic-controllability)))
      (is (null (next-solution solver))))))

(test dynamic-two-activities-controllable
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t)))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:simple-temporal e3 e2
                                                   :lower-bound 0 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:probabilistic-duration
                               e1 e2 :distribution (list 'normal :mean 8.5 :variance (expt 0.22 2)))
                              :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:probabilistic-duration
                               e1 e3 :distribution (list 'normal :mean 7.5 :variance (expt 0.22 2)))
                              :contingent-p t))
    (odo:add-chance-constraint! csp (odo:make-temporal-chance-constraint :failure-probability 0.05))
    (let ((solver (make-csp-solver
                   csp
                   :search-method :depth-first
                   :constraint-system-description
                   *temporal-network-solving-constraint-system-description*
                   :temporal-network-solver :pstn-cc-dynamic-controllability)))
      (is (not (null (next-solution solver)))))))

(test dynamic-two-rover
  (let ((csp (odo:make-csp))
        (case (odo:make-variable 'member :name :case :members '(a b)))
        (start (odo:make-variable 'real :name :start))
        (loc1 (odo:make-variable 'real :name :loc1))
        (loc2 (odo:make-variable 'real :name :loc2))
        (loc3 (odo:make-variable 'real :name :loc3))
        (loc4 (odo:make-variable 'real :name :loc4))
        (loc5 (odo:make-variable 'real :name :loc5))
        (loc3end (odo:make-variable 'real :name :loc3end :uncontrollable-p t))
        (loc4end (odo:make-variable 'real :name :loc4end :uncontrollable-p t)))
    ;; Rover 1
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:simple-temporal start loc1
                                                   :lower-bound 1 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:simple-temporal loc1 loc3
                                                   :lower-bound 1 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:probabilistic-duration
                               loc3 loc3end :distribution (list 'normal :mean 4 :variance 1))
                              :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:simple-temporal loc3end loc5
                                                   :lower-bound 2 :upper-bound 17)))
    ;; Rover 2
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:probabilistic-duration
                               loc4 loc4end :distribution (list 'normal :mean 3 :variance (expt 0.5 2)))
                              :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                              (odo:simple-temporal loc4end loc5
                                                   :lower-bound 1 :upper-bound 5)))
    (flet ((add-case (c lb1 ub1 lb2 ub2)
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                           (odo:simple-temporal start loc2
                                                :lower-bound lb1 :upper-bound ub1))))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                           (odo:simple-temporal loc2 loc4
                                                :lower-bound lb2 :upper-bound ub2))))))
      (add-case 'a 3 6 1 11)     ;; yes SC
      (add-case 'b 1 1 1 1)      ;; not SC
      (odo:add-chance-constraint! csp (odo:make-temporal-chance-constraint :failure-probability 0.10))
      (iter
        (with solver = (make-csp-solver
                        csp
                        :search-method :depth-first
                        :constraint-system-description
                        *temporal-network-solving-constraint-system-description*
                        :temporal-network-solver :pstn-cc-dynamic-controllability))
        (for solution next (aif (next-solution solver) it (terminate)))
        (collect solution into all-solutions)
        (finally
         (is (= 1 (length all-solutions)))
         (flet ((get-case (sol)
                  (odo:assigned-value (odo:state-space-get sol :case))))
           (is-true (find 'a all-solutions :key #'get-case))))))))
