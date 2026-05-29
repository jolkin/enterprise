(uiop:define-package #:opsat-v3/test/subsolvers/temporal-networks/relaxation
    (:use #:cl
          #:opsat-v3
          #:opsat-v3/odo/relaxation
          #:fiveam
          #:iterate)
  (:import-from #:odo))

(in-package :opsat-v3/test/subsolvers/temporal-networks/relaxation)

(def-suite :opsat-v3/subsolvers/temporal-networks/relaxation-stn :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/relaxation-stn)

(defun constraint-bound-type-comparator (a b)
  (and ;; constraint the same
   (equal (odo:name (car a)) (odo:name (car b)))
   ;; bound type the same
   (eql (cdr a) (cdr b))))

(test simple-relaxation
  "Three constraints where two are in conflict"
  (let* ((csp (odo:make-csp))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2))
         (e3 (odo:make-variable 'real :name :e3))
         (c (odo:make-constraint
             (odo:simple-temporal e1 e2
                              :lower-bound 10 :upper-bound 20)
             :annotations (list :lb-relaxable-p t
                                :lb-cost-ratio 2
                                :ub-relaxable-p t
                                :ub-cost-ratio 0.5))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 0 :upper-bound 9)
                          :annotations (list :ub-relaxable-p t
                                             :ub-cost-ratio 3)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 10 :upper-bound 15)))
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stn-consistency))
                  (sol (next-solution solver))
                  (relaxation (odo:annotation sol :relaxation)))
             (is (not (null sol)))
             (is (~= (get-temporal-relaxation-value relaxation c :LB)
                     1.0))))))

(test no-relaxation
  "Same problem as above except no relaxation can be found"
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 10 :upper-bound 20)
                          :annotations (list :lb-relaxable-p nil
                                             :lb-cost-ratio 2
                                             :ub-relaxable-p t
                                             :ub-cost-ratio 0.5)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 0 :upper-bound 9)
                          :annotations (list :ub-relaxable-p nil
                                             :ub-cost-ratio 3)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 10 :upper-bound 15)))
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stn-consistency))
                  (sol (next-solution solver)))
             (is (null sol))))))

(test multiple-relaxation
  "Multiple conflicts are discovered and resolved"

  ;;  /----------------[20, 40]----------------\
  ;; o                                         o
  ;;  \ /------[25, 35]---------\              /
  ;;   o                         o--[20, 25]--o
  ;;   \--[10, 10]--o--[5, 10]--/

  (let* ((csp (odo:make-csp))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2))
         (e3 (odo:make-variable 'real :name :e3))
         (e4 (odo:make-variable 'real :name :e4))
         (e5 (odo:make-variable 'real :name :e5))
         (e6 (odo:make-variable 'real :name :e6))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e6
                               :lower-bound 20 :upper-bound 40)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 2
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 0.5)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 0)))
         (c3 (odo:make-constraint
              (odo:simple-temporal e2 e4
                               :lower-bound 25 :upper-bound 35)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 2
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 0.5)))
         (c4 (odo:make-constraint
              (odo:simple-temporal e2 e3
                               :lower-bound 10 :upper-bound 10)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 2
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 0.5)))
         (c5 (odo:make-constraint
              (odo:simple-temporal e3 e4
                               :lower-bound 5 :upper-bound 10)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 2
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 0.5)))
         (c6 (odo:make-constraint
              (odo:simple-temporal e4 e5
                               :lower-bound 20 :upper-bound 25)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 2
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 0.5)))
         (c7 (odo:make-constraint
              (odo:simple-temporal e5 e6
                               :lower-bound 0))))
    (loop :for e :in (list e1 e2 e3 e4 e5 e6)
       :do (odo:state-space-add! csp e))
    (loop :for c :in (list c1 c2 c3 c4 c5 c6 c7)
       :do (odo:add-constraint! csp c))
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stn-consistency))
                  (sol (next-solution solver))
                  (relaxation (odo:annotation sol :relaxation)))
             (is (not (null sol)))
             (is (~= (get-temporal-relaxation-value relaxation c1 :UB)
                     5.0))
             (is (or (~= (get-temporal-relaxation-value relaxation c4 :UB)
                         5.0)
                     (~= (get-temporal-relaxation-value relaxation c5 :UB)
                         5.0)))))))

(test choices-with-relaxation
  "Choice implies different conflicts"

  ;;  /----------------[20, 40]----------------\
  ;; o   a                                     o
  ;;  \ /------[25, 35]---------\              /
  ;;   o b                       o--[20, 25]--o
  ;;   \------[15, 20]-----------/
  ;;   \ c                      /
  ;;   \--[10, 10]-o-[15, 20]--/

  (let* ((csp (odo:make-csp))
         (choice (odo:make-variable 'member :name :choice :members '(a b c)))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2))
         (e3 (odo:make-variable 'real :name :e3))
         (e4 (odo:make-variable 'real :name :e4))
         (e5 (odo:make-variable 'real :name :e5))
         (e6 (odo:make-variable 'real :name :e6))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e6
                               :lower-bound 20 :upper-bound 40)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 2
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 5)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 0)))
         (c3 (odo:make-constraint
              (odo:-> (odo:equal choice 'a)
                  (odo:simple-temporal e2 e4
                                   :lower-bound 25 :upper-bound 35))
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 4
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 3)))
         (c4 (odo:make-constraint
              (odo:-> (odo:equal choice 'b)
                  (odo:simple-temporal e2 e4
                                   :lower-bound 15 :upper-bound 20))
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 4
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 3)))
         (c5 (odo:make-constraint
              (odo:-> (odo:equal choice 'c)
                  (odo:simple-temporal e2 e3
                                   :lower-bound 10 :upper-bound 10))
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 3
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 10)))
         (c6 (odo:make-constraint
              (odo:-> (odo:equal choice 'c)
                  (odo:simple-temporal e3 e4
                                   :lower-bound 15 :upper-bound 20))
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 2
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 5)))
         (c7 (odo:make-constraint
              (odo:simple-temporal e4 e5
                               :lower-bound 20 :upper-bound 25)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 3
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 5)))
         (c8 (odo:make-constraint
              (odo:simple-temporal e5 e6
                               :lower-bound 0))))
    (odo:state-space-add! csp choice)
    (loop :for e :in (list e1 e2 e3 e4 e5 e6)
       :do (odo:state-space-add! csp e))
    (loop :for c :in (list c1 c2 c3 c4 c5 c6 c7 c8)
       :do (odo:add-constraint! csp c))
    (loop :for method :in (list :a-star :depth-first)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stn-consistency))
                  sol
                  relaxation
                  (a-done nil)
                  (b-done nil)
                  (c-done nil))
             (loop :for i :from 0 :to 2
                :do (setf sol (next-solution solver))
                (is (not (null sol)))
                (setf relaxation (odo:annotation sol :relaxation))
                (case (odo:assigned-value (odo:state-space-get sol :choice))
                  (a
                   (is (~= (get-temporal-relaxation-value relaxation c7 :LB)
                           5.0))
                   (setf a-done t))
                  (b
                   (is (null relaxation))
                   (setf b-done t))
                  (c
                   (is (~= (get-temporal-relaxation-value relaxation c6 :LB)
                           5.0))
                   (setf c-done t))))
             (is (and a-done b-done c-done))))))

(def-suite :opsat-v3/subsolvers/temporal-networks/relaxation-sc :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/relaxation-sc)

(test relax-controllable-sc
  "Three constraints where two are in conflict"
  (let* ((csp (odo:make-csp))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e3
                               :lower-bound 0 :upper-bound 60)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 2
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 0.5)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 20 :upper-bound 30)
              :contingent-p t))
         (c3 (odo:make-constraint
              (odo:simple-temporal e2 e3
                               :lower-bound 25 :upper-bound 30)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 2
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 0.5))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp c3)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stnu-strong-controllability))
                  (sol (next-solution solver))
                  (relaxation (odo:annotation sol :relaxation)))
             (is (not (null sol)))
             (is (~= (get-temporal-relaxation-value relaxation c3 :UB)
                          5.0))))))

(test relax-uncontrollable-sc
  "Three constraints where two are in conflict"
  (let* ((csp (odo:make-csp))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e3
                               :lower-bound 0 :upper-bound 60)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 20 :upper-bound 30)
              :contingent-p t
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 0.5
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2)))
         (c3 (odo:make-constraint
              (odo:simple-temporal e2 e3
                               :lower-bound 25 :upper-bound 30))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp c3)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stnu-strong-controllability))
                  (sol (next-solution solver))
                  (relaxation (odo:annotation sol :relaxation)))
             (is (not (null sol)))
             (is (~= (get-temporal-relaxation-value relaxation c2 :LB)
                     -5.0))))))

(test relax-uncontrollable-sc-no-sol
  "relaxation would require contingent constraint's lb to be larger than its ub"
  (let* ((csp (odo:make-csp))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2))
         (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e3
                               :lower-bound 0 :upper-bound 120)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 70 :upper-bound 70)))
         (c3 (odo:make-constraint
              (odo:simple-temporal e2 e3
                               :lower-bound 140 :upper-bound 150)
              :contingent-p t
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 0.5
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp c3)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stnu-strong-controllability))
                  (sol (next-solution solver)))
             (is (null sol))))))


(def-suite :opsat-v3/subsolvers/temporal-networks/relaxation-dc :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/relaxation-dc)

(test relax-controllable-dc
  (let* ((csp (odo:make-csp))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c (odo:make-constraint
             (odo:simple-temporal e1 e3
                              :lower-bound 0 :upper-bound 50)
             :annotations (list :lb-relaxable-p t
                                :lb-cost-ratio 0.5
                                :ub-relaxable-p t
                                :ub-cost-ratio 2))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 20 :upper-bound 30)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e3
                                           :lower-bound 40 :upper-bound 45)))
    (odo:add-constraint! csp c)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stnu-dynamic-controllability))
                  (sol (next-solution solver))
                  (relaxation (odo:annotation sol :relaxation)))
             (is (not (null sol)))
             (is (~= (get-temporal-relaxation-value relaxation c :UB)
                     20.0))))))

(test relax-uncontrollable-dc
  (let* ((csp (odo:make-csp))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 5 :upper-bound 30)
              :contingent-p t
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 0.5
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e3 e2
                               :lower-bound 1 :upper-bound 1)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 1
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (loop :for method :in (list :a-star :depth-first)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stnu-dynamic-controllability))
                  sol
                  relaxation)
             (loop :for i :from 0 :to 2
                :do (setf sol (next-solution solver))
                (setf relaxation (odo:annotation sol :relaxation))
                (is (not (null sol)))
                (is (or (~= (get-temporal-relaxation-value relaxation c2 :LB)
                            1.0)
                        (~= (get-temporal-relaxation-value relaxation c1 :LB)
                            -25.0)
                        (and (~= (get-temporal-relaxation-value relaxation c2 :LB)
                                 1.0)
                             (~= (get-temporal-relaxation-value relaxation c1 :LB)
                                 -24.0)))))
             (setf sol (next-solution solver))
             (is (null sol))))))

(test relax-uncontrollable-dc-no-sol
  "relaxation would require contingent constraint's lb to be larger than its ub"
  (let* ((csp (odo:make-csp))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2))
         (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e3
                               :lower-bound 0 :upper-bound 120)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 70 :upper-bound 70)))
         (c3 (odo:make-constraint
              (odo:simple-temporal e2 e3
                               :lower-bound 140 :upper-bound 150)
              :contingent-p t
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 0.5
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp c3)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
       :do (let* ((solver (make-csp-solver
                           csp
                           :search-method method
                           :constraint-system-description
                           *temporal-network-solving-constraint-system-description*
                           :temporal-network-solver :stnu-dynamic-controllability))
                  (sol (next-solution solver)))
             (is (null sol))))))

(test relax-uncontrollable-dc-optimality-a-star
  (let* ((csp (odo:make-csp :objective-goal :maximize))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 5 :upper-bound 30)
              :contingent-p t
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 0.5
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e3 e2
                               :lower-bound 1 :upper-bound 1)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 1
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (let* ((solver (make-csp-solver
                    csp
                    :search-method :a-star
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           sol
           relaxation)
      ;; First solution, cost 1
      (setf sol (next-solution solver))
      (setf relaxation (odo:annotation sol :relaxation))
      (is (not (null sol)))
      (is (~= (get-temporal-relaxation-value relaxation c2 :LB)
              1.0))
      ;; Second solution, cost 12.5
      (setf sol (next-solution solver))
      (setf relaxation (odo:annotation sol :relaxation))
      (is (not (null sol)))
      (is (~= (get-temporal-relaxation-value relaxation c1 :LB)
              -25.0))
      ;; Third solution, both conditions for negative cycle is resolve, cost 13
      (setf sol (next-solution solver))
      (setf relaxation (odo:annotation sol :relaxation))
      (is (not (null sol)))
      (is (and (~= (get-temporal-relaxation-value relaxation c2 :LB)
                   1.0)
               (~= (get-temporal-relaxation-value relaxation c1 :LB)
                   -24.0)))
      ;; No more solution
      (setf sol (next-solution solver))
      (is (null sol)))))

(test relax-uncontrollable-dc-optimality-bb
  (let* ((csp (odo:make-csp :objective-goal :maximize))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 5 :upper-bound 30)
              :contingent-p t
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 0.5
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e3 e2
                               :lower-bound 1 :upper-bound 1)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 1
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (let* ((solver (make-csp-solver
                    csp
                    :search-method :branch-and-bound
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           sol
           relaxation)
      ;; First solution, cost 12.5
      (setf sol (next-solution solver))
      (setf relaxation (odo:annotation sol :relaxation))
      (is (not (null sol)))
      (is (~= (get-temporal-relaxation-value relaxation c1 :LB)
              -25.0))
      ;; Second solution, cost 1
      (setf sol (next-solution solver))
      (setf relaxation (odo:annotation sol :relaxation))
      (is (not (null sol)))
      (is (~= (get-temporal-relaxation-value relaxation c2 :LB)
              1.0))
      ;; No more solution
      (setf sol (next-solution solver))
      (is (null sol)))))

(test relax-uncontrollable-dc-optimality-a-star-objective-fcn
  (let* ((csp (odo:make-csp :objective-goal :maximize))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e2
                               :lower-bound 5 :upper-bound 30)
              :contingent-p t
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 0.5
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2)))
         (c2 (odo:make-constraint
              (odo:simple-temporal e3 e2
                               :lower-bound 1 :upper-bound 1)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 1
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2)))
         (d1 (odo:make-variable 'integer :min 0 :max 5 :name :d1)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp d1)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (setf (odo:objective-function csp) d1)
    (let* ((solver (make-csp-solver
                    csp
                    :search-method :a-star
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           sol
           relaxation)
      ;; First solution, cost 1
      (setf sol (next-solution solver))
      (setf relaxation (odo:annotation sol :relaxation))
      (is (not (null sol)))
      (is (~= (get-temporal-relaxation-value relaxation c2 :LB)
              1.0)))))

(def-suite :opsat-v3/subsolvers/temporal-networks/relaxation-cc :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/relaxation-cc)

(test relax-chance-constraint
  (let* ((csp (odo:make-csp :objective-goal :maximize))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e3
                                   :lower-bound 0 :upper-bound 50)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 5
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 5)
              :name :e1->e3))
         (c2 (odo:make-constraint
              (odo:simple-temporal e2 e3
                                   :lower-bound 40 :upper-bound 45)
              :name :e2->e3))
         (dur (odo:make-constraint
               (odo:probabilistic-duration
                e1 e2
                :distribution (list 'normal :mean 5 :variance 25))
               :contingent-p t
               :name :e1->e2))
         (cc (odo:make-temporal-chance-constraint
              :failure-probability 0.05
              :annotations (list :relaxable-p t
                                 :cost-ratio 1))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp dur)
    (odo:add-chance-constraint! csp cc)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
          :do (let* ((solver (make-csp-solver
                              csp
                              :search-method method
                              :constraint-system-description
                              *temporal-network-solving-constraint-system-description*
                              :temporal-network-solver :pstn-cc-dynamic-controllability))
                     (sol (next-solution solver))
                     (relaxation (odo:annotation sol :relaxation))
                     (risk-allocation (odo:annotation sol :risk-allocation)))
                (is (not (null sol)))
                (is (<= (gethash (cons (odo:name dur) :LB) risk-allocation) 0.01))
                (is (>= (gethash (cons (odo:name dur) :LB) risk-allocation) 0.0))
                (is (~= (gethash (cons (odo:name dur) :UB) risk-allocation) 10.0))
                (is (~= (get-risk 5 25
                                  (gethash (cons (odo:name dur) :LB) risk-allocation)
                                  (gethash (cons (odo:name dur) :UB) risk-allocation))
                        (+ (get-chance-constraint-relaxation-value relaxation cc)
                           0.05)))))

    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
          :do (let* ((solver (make-csp-solver
                              csp
                              :search-method method
                              :constraint-system-description
                              *temporal-network-solving-constraint-system-description*
                              :temporal-network-solver :pstn-cc-strong-controllability))
                     (sol (next-solution solver)))
                (is (null sol))))))

(test relax-chance-constraint-2
  (let* ((csp (odo:make-csp :objective-goal :maximize))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c1 (odo:make-constraint
              (odo:simple-temporal e1 e3
                                   :lower-bound 0 :upper-bound 50)
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 1
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 1)
              :name :e1->e3))
         (c2 (odo:make-constraint
              (odo:simple-temporal e2 e3
                                   :lower-bound 40 :upper-bound 45)
              :name :e2->e3))
         (dur (odo:make-constraint
               (odo:probabilistic-duration
                e1 e2
                :distribution (list 'normal :mean 5 :variance 25))
               :contingent-p t
               :name :e1->e2))
         (cc (odo:make-temporal-chance-constraint
              :failure-probability 0.05
              :annotations (list :relaxable-p t
                                 :cost-ratio 100))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c1)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp dur)
    (odo:add-chance-constraint! csp cc)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
          :do (let* ((solver (make-csp-solver
                              csp
                              :search-method method
                              :constraint-system-description
                              *temporal-network-solving-constraint-system-description*
                              :temporal-network-solver :pstn-cc-dynamic-controllability))
                     (sol (next-solution solver))
                     (relaxation (odo:annotation sol :relaxation))
                     (risk-allocation (odo:annotation sol :risk-allocation)))
                (is (not (null sol)))
                (is (~= (get-risk 5 25
                                  (gethash (cons (odo:name dur) :LB) risk-allocation)
                                  (gethash (cons (odo:name dur) :UB) risk-allocation))
                        (+ (get-chance-constraint-relaxation-value relaxation cc)
                           0.05)))
                (is (>= (get-temporal-relaxation-value relaxation c1 :UB) 5.0))))))

(test relax-chance-constraint-simple-sc
  (let* ((csp (odo:make-csp :objective-goal :maximize))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c2 (odo:make-constraint
              (odo:simple-temporal e2 e3
                                   :lower-bound 40 :upper-bound 45)
              :name :e2->e3
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 1
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 2)))
         (dur (odo:make-constraint
               (odo:probabilistic-duration
                e1 e2
                :distribution (list 'normal :mean 25 :variance 25))
               :contingent-p t
               :name :e1->e2))
         (cc (odo:make-temporal-chance-constraint
              :failure-probability 0.05
              :annotations (list :relaxable-p nil
                                 :cost-ratio 1))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp dur)
    (odo:add-chance-constraint! csp cc)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
          :do (let* ((solver (make-csp-solver
                              csp
                              :search-method method
                              :constraint-system-description
                              *temporal-network-solving-constraint-system-description*
                              :temporal-network-solver :pstn-cc-strong-controllability))
                     (sol (next-solution solver))
                     (relaxation (odo:annotation sol :relaxation))
                     (risk-allocation (odo:annotation sol :risk-allocation)))
                (is (not (null sol)))
                ;; The 95% prob mass is allocated roughly from [15, 35], which makes a relaxation of ~15 needed
                (is (and (> (get-temporal-relaxation-value relaxation c2 :LB) 14)
                         (< (get-temporal-relaxation-value relaxation c2 :LB) 15)))))))

(test relax-chance-constraint-simple-sc-2
  (let* ((csp (odo:make-csp :objective-goal :maximize))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c2 (odo:make-constraint
              (odo:simple-temporal e2 e3
                                   :lower-bound 40 :upper-bound 45)
              :name :e2->e3
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 100
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 200)))
         (dur (odo:make-constraint
               (odo:probabilistic-duration
                e1 e2
                :distribution (list 'normal :mean 25 :variance 25))
               :contingent-p t
               :name :e1->e2))
         (cc (odo:make-temporal-chance-constraint
              :failure-probability 0.05
              :annotations (list :relaxable-p t
                                 :cost-ratio 1))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp dur)
    (odo:add-chance-constraint! csp cc)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
          :do (let* ((solver (make-csp-solver
                              csp
                              :search-method method
                              :constraint-system-description
                              *temporal-network-solving-constraint-system-description*
                              :temporal-network-solver :pstn-cc-strong-controllability))
                     (sol (next-solution solver))
                     (relaxation (odo:annotation sol :relaxation))
                     (risk-allocation (odo:annotation sol :risk-allocation)))
                (is (not (null sol)))
                ;; relaxing chance constraint as the cost is small
                (is (~= (get-risk 25 25
                                  (gethash (cons (odo:name dur) :LB) risk-allocation)
                                  (gethash (cons (odo:name dur) :UB) risk-allocation))
                        (+ (get-chance-constraint-relaxation-value relaxation cc)
                           0.05)))
                (is (~= (- (gethash (cons (odo:name dur) :UB) risk-allocation)
                           (gethash (cons (odo:name dur) :LB) risk-allocation))
                        5.0))))))

;; TODO: error reason can be found in ipopt-debug
;; (test relax-chance-constraint-simple-dc
;;   (let* ((csp (odo:make-csp :objective-goal :maximize))
;;          (e1 (odo:make-variable 'real :name :e1))
;;          (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
;;          (e3 (odo:make-variable 'real :name :e3))
;;          (c2 (odo:make-constraint
;;               (odo:simple-temporal e3 e2
;;                                    :lower-bound 1 :upper-bound 11)
;;               :name :e3->e2
;;               :annotations (list :lb-relaxable-p t
;;                                  :lb-cost-ratio 1
;;                                  :ub-relaxable-p t
;;                                  :ub-cost-ratio 2)))
;;          (dur (odo:make-constraint
;;                (odo:probabilistic-duration
;;                 e1 e2
;;                 :distribution (list 'normal :mean 25 :variance 25))
;;                :contingent-p t
;;                :name :e1->e2))
;;          (cc (odo:make-temporal-chance-constraint
;;               :failure-probability 0.05
;;               :annotations (list :relaxable-p nil
;;                                  :cost-ratio 1))))
;;     (odo:state-space-add! csp e1)
;;     (odo:state-space-add! csp e2)
;;     (odo:state-space-add! csp e3)
;;     (odo:add-constraint! csp c2)
;;     (odo:add-constraint! csp dur)
;;     (odo:add-chance-constraint! csp cc)
;;     (loop :for method :in (list :a-star :depth-first :branch-and-bound)
;;           :do (let* ((solver (make-csp-solver
;;                               csp
;;                               :search-method method
;;                               :constraint-system-description
;;                               *temporal-network-solving-constraint-system-description*
;;                               :temporal-network-solver :pstn-cc-dynamic-controllability))
;;                      (sol (next-solution solver))
;;                      (relaxation (odo:annotation sol :relaxation))
;;                      (risk-allocation (odo:annotation sol :risk-allocation)))
;;                 (format t "~A~%" (odo:relaxation-list relaxation))
;;                 ;; a-star to return the solution where it relaxes c2 by 1.
;;                 (is (not (null sol)))))))

(test relax-chance-constraint-simple-dc-2
  (let* ((csp (odo:make-csp :objective-goal :maximize))
         (e1 (odo:make-variable 'real :name :e1))
         (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
         (e3 (odo:make-variable 'real :name :e3))
         (c2 (odo:make-constraint
              (odo:simple-temporal e3 e2
                                   :lower-bound 1 :upper-bound 11)
              :name :e3->e2
              :annotations (list :lb-relaxable-p t
                                 :lb-cost-ratio 100
                                 :ub-relaxable-p t
                                 :ub-cost-ratio 200)))
         (dur (odo:make-constraint
               (odo:probabilistic-duration
                e1 e2
                :distribution (list 'normal :mean 25 :variance 25))
               :contingent-p t
               :name :e1->e2))
         (cc (odo:make-temporal-chance-constraint
              :failure-probability 0.05
              :annotations (list :relaxable-p t
                                 :cost-ratio 1))))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp c2)
    (odo:add-constraint! csp dur)
    (odo:add-chance-constraint! csp cc)
    (loop :for method :in (list :a-star :depth-first :branch-and-bound)
          :do (let* ((solver (make-csp-solver
                              csp
                              :search-method method
                              :constraint-system-description
                              *temporal-network-solving-constraint-system-description*
                              :temporal-network-solver :pstn-cc-dynamic-controllability))
                     (sol (next-solution solver))
                     (relaxation (odo:annotation sol :relaxation))
                     (risk-allocation (odo:annotation sol :risk-allocation)))
                (is (not (null sol)))
                (is (~= (get-risk 25 25
                                  (gethash (cons (odo:name dur) :LB) risk-allocation)
                                  (gethash (cons (odo:name dur) :UB) risk-allocation))
                        (+ (get-chance-constraint-relaxation-value relaxation cc)
                           0.05)))
                (is (~= (- (gethash (cons (odo:name dur) :UB) risk-allocation)
                           (gethash (cons (odo:name dur) :LB) risk-allocation))
                        10.0))))))

(defun ~= (a b)
  (unless (or (null a)
              (null b))
    (< (abs (- a b)) 1d-5)))

(defun get-risk (mean variance lb ub)
  (let* ((prob-dist (make-instance 'probability-distribution:normal-distribution
                                   :mean mean
                                   :variance variance))
         (cdf-fun (probability-distribution:cdf prob-dist)))
    (- 1 (- (funcall cdf-fun ub)
            (funcall cdf-fun lb)))))
