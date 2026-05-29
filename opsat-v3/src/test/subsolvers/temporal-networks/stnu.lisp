(uiop:define-package #:opsat-v3/test/subsolvers/temporal-networks/stnu
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:anaphora)
  (:import-from #:odo))

(in-package :opsat-v3/test/subsolvers/temporal-networks/stnu)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; STRONG CONTROLLABILITY TESTS
;;; See temporal-controllability/tests/test-sc.lisp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-suite :opsat-v3/subsolvers/temporal-networks/stnu-sc :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/stnu-sc)

(test uncontrollable-plus-controllable
  "Try to fit an uncontrollable duration followed by a controllable one
   within a [0, 60] requirement."
  (let ((csp (odo:make-csp))
        (case (odo:make-variable 'member :name :case :members '(a b c d)))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3)))
    (odo:state-space-add! csp case)
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 0 :upper-bound 60)))
    (flet ((add-case (c lb1 ub1 lb2 ub2)
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:simple-temporal e1 e2
                                        :lower-bound lb1 :upper-bound ub1))
                   :contingent-p t))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:simple-temporal e2 e3
                                        :lower-bound lb2 :upper-bound ub2))))))
      (add-case 'a 20 30 30 40)     ;; yes SC, max 30 + min 30 = 60
      (add-case 'b 20 30 35 50)     ;; not SC, max 30 + min 35 > 60
      (add-case 'c 20 30 25 30)     ;; not SC, [25, 30] has too little slack
      (add-case 'd 20 25 25 30))    ;; yes SC, slack requirement reduced to 5
    (iter
      (with solver = (make-csp-solver
                      csp
                      :search-method :depth-first
                      :constraint-system-description
                      *temporal-network-solving-constraint-system-description*
                      :temporal-network-solver :stnu-strong-controllability))
      (for solution next (aif (next-solution solver) it (terminate)))
      (collect solution into all-solutions)
      (finally
        (is (= 2 (length all-solutions)))
        (flet ((get-case (sol)
                 (odo:assigned-value (odo:state-space-get sol :case))))
          (is (find 'a all-solutions :key #'get-case))
          (is (find 'd all-solutions :key #'get-case)))))))

(test two-controllables
  "Try to fit two controllable durations within a [0, 60] requirement.
   This should behave just like an STN."
  (let ((csp (odo:make-csp))
        (case (odo:make-variable 'member :name :case :members '(a b c)))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3)))
    (odo:state-space-add! csp case)
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 0 :upper-bound 60)))
    (flet ((add-case (c lb1 ub1 lb2 ub2)
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:simple-temporal e1 e2
                                        :lower-bound lb1 :upper-bound ub1))))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:simple-temporal e2 e3
                                        :lower-bound lb2 :upper-bound ub2))))))
      (add-case 'a 0 30 0 30)       ;; yes SC
      (add-case 'b 0 40 0 30)       ;; yes SC
      (add-case 'c 70 80 0 30))     ;; not SC
    (iter
      (with solver = (make-csp-solver
                      csp
                      :search-method :depth-first
                      :constraint-system-description
                      *temporal-network-solving-constraint-system-description*
                      :temporal-network-solver :stnu-strong-controllability))
      (for solution next (aif (next-solution solver) it (terminate)))
      (collect solution into all-solutions)
      (finally
        (is (= 2 (length all-solutions)))
        (flet ((get-case (sol)
                 (odo:assigned-value (odo:state-space-get sol :case))))
          (is (find 'a all-solutions :key #'get-case))
          (is (find 'b all-solutions :key #'get-case)))))))

(test two-uncontrollables
  "Try to fit two uncontrollable durations within a [30, 60] requirement."
  (let ((csp (odo:make-csp))
        (case (odo:make-variable 'member :name :case :members '(a b c d)))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t)))
    (odo:state-space-add! csp case)
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 30 :upper-bound 60)))
    (flet ((add-case (c lb1 ub1 lb2 ub2)
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:simple-temporal e1 e2
                                        :lower-bound lb1 :upper-bound ub1))
                   :contingent-p t))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:simple-temporal e2 e3
                                        :lower-bound lb2 :upper-bound ub2))
                   :contingent-p t))))
      (add-case 'a 0 30 0 30)       ;; not SC
      (add-case 'b 15 30 15 30)     ;; yes SC
      (add-case 'c 15 30 25 40)     ;; not SC
      (add-case 'd 15 20 25 40))    ;; yes SC
    (iter
      (with solver = (make-csp-solver
                      csp
                      :search-method :depth-first
                      :constraint-system-description
                      *temporal-network-solving-constraint-system-description*
                      :temporal-network-solver :stnu-strong-controllability))
      (for solution next (aif (next-solution solver) it (terminate)))
      (collect solution into all-solutions)
      (finally
        (is (= 2 (length all-solutions)))
        (flet ((get-case (sol)
                 (odo:assigned-value (odo:state-space-get sol :case))))
          (is (find 'b all-solutions :key #'get-case))
          (is (find 'd all-solutions :key #'get-case)))))))

(test cross-thread
  "Two parallel threads of execution are linked by a cross-thread
   requirement."
  (let ((csp (odo:make-csp))
        (case (odo:make-variable 'member :name :case :members '(a b c)))
        (start (odo:make-variable 'real :name :start))
        (e11 (odo:make-variable 'real :name :e11))
        (e12 (odo:make-variable 'real :name :e12 :uncontrollable-p t))
        (e13 (odo:make-variable 'real :name :e13))
        (e14 (odo:make-variable 'real :name :e14 :uncontrollable-p t))
        (e15 (odo:make-variable 'real :name :e15))
        (e21 (odo:make-variable 'real :name :e21))
        (e22 (odo:make-variable 'real :name :e22 :uncontrollable-p t))
        (e23 (odo:make-variable 'real :name :e23))
        (e24 (odo:make-variable 'real :name :e24 :uncontrollable-p t))
        (e25 (odo:make-variable 'real :name :e25))
        (end (odo:make-variable 'real :name :end)))
    (odo:state-space-add! csp case)
    (odo:state-space-add! csp start)
    (odo:state-space-add! csp e11)
    (odo:state-space-add! csp e12)
    (odo:state-space-add! csp e13)
    (odo:state-space-add! csp e14)
    (odo:state-space-add! csp e15)
    (odo:state-space-add! csp e21)
    (odo:state-space-add! csp e22)
    (odo:state-space-add! csp e23)
    (odo:state-space-add! csp e24)
    (odo:state-space-add! csp e25)
    (odo:state-space-add! csp end)
    ;; Thread 1
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal start e11
                                           :lower-bound 0 :upper-bound 0)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e11 e12
                                           :lower-bound 0 :upper-bound 50)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e13 e14
                                           :lower-bound 0 :upper-bound 50)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e14 e15
                                           :lower-bound 0)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e15 end
                                           :lower-bound 0 :upper-bound 0)))
    ;; Thread 2
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal start e21
                                           :lower-bound 0 :upper-bound 0)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e21 e22
                                           :lower-bound 0 :upper-bound 50)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e23 e24
                                           :lower-bound 0 :upper-bound 50)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e24 e25
                                           :lower-bound 0)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e25 end
                                           :lower-bound 0 :upper-bound 0)))
    ;; Cross-thread constraint
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e13 e24
                                           :lower-bound -25 :upper-bound 25)))
    ;; Controllable wait constraints whose durations get modified
    (flet ((add-case (c lb ub)
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:simple-temporal e12 e13
                                        :lower-bound lb :upper-bound ub))))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal case c)
                       (odo:simple-temporal e22 e23
                                        :lower-bound lb :upper-bound ub))))))
      (add-case 'a 0 odo:+infinity+)    ;; yes SC
      (add-case 'b 0 50)            ;; not SC
      (add-case 'c 0 75))           ;; yes SC
    (iter
      (with solver = (make-csp-solver
                      csp
                      :search-method :depth-first
                      :constraint-system-description
                      *temporal-network-solving-constraint-system-description*
                      :temporal-network-solver :stnu-strong-controllability))
      (for solution next (aif (next-solution solver) it (terminate)))
      (collect solution into all-solutions)
      (finally
        (is (= 2 (length all-solutions)))
        (flet ((get-case (sol)
                 (odo:assigned-value (odo:state-space-get sol :case))))
          (is (find 'a all-solutions :key #'get-case))
          (is (find 'c all-solutions :key #'get-case)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; DYNAMIC CONTROLLABILITY TESTS
;;; See temporal-controllability/tests/test-dc.lisp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-suite :opsat-v3/subsolvers/temporal-networks/stnu-dc :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/stnu-dc)

(test dc-uncontrollable-1
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3)))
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
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 0 :upper-bound 50)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-2
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 5 :upper-bound 30)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e3
                                           :lower-bound 40 :upper-bound 45)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 0 :upper-bound 50)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-3
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 5 :upper-bound 30)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e3 e2
                                           :lower-bound 1 :upper-bound 1)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-4
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3))
        (e4 (odo:make-variable 'real :name :e4 :uncontrollable-p t))
        (e5 (odo:make-variable 'real :name :e5))
        (e6 (odo:make-variable 'real :name :e6 :uncontrollable-p t))
        (e7 (odo:make-variable 'real :name :e7)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp e4)
    (odo:state-space-add! csp e5)
    (odo:state-space-add! csp e6)
    (odo:state-space-add! csp e7)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 3 :upper-bound 1000000)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e3
                                           :lower-bound -1 :upper-bound 100000)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e3 e4
                                           :lower-bound 1 :upper-bound 5.5)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e4 e5
                                           :lower-bound 0 :upper-bound 100000)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e5 e6
                                           :lower-bound 10 :upper-bound 14.5)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e6 e7
                                           :lower-bound 0 :upper-bound 100000)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e7
                                           :lower-bound 5 :upper-bound 18)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-5
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 1 :upper-bound 10)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e3 e2
                                           :lower-bound 1 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 1 :upper-bound 8)
                          :contingent-p t))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-6
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 0 :upper-bound 10)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e3 e2
                                           :lower-bound 0 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 0 :upper-bound 8)
                          :contingent-p t))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-7
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 1 :upper-bound 10)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e3 e2
                                           :lower-bound 1 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 1 :upper-bound 8)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-8
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 1 :upper-bound 8)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e3 e2
                                           :lower-bound 1 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 1 :upper-bound 10)
                          :contingent-p t))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-9
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3))
        (e4 (odo:make-variable 'real :name :e4))
        (e5 (odo:make-variable 'real :name :e5 :uncontrollable-p t)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp e4)
    (odo:state-space-add! csp e5)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e5
                                           :lower-bound 0.6294 :upper-bound 18.8554)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 1 :upper-bound 20)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e5
                                           :lower-bound 0 :upper-bound 100)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e3
                                           :lower-bound 1 :upper-bound 100)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e3 e4
                                           :lower-bound 1.5 :upper-bound 100)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e4
                                           :lower-bound 0 :upper-bound 3.5)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-10
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 3 :upper-bound 3.5)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 4 :upper-bound 6)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 2 :upper-bound 3.5)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-uncontrollable-11
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3))
        (e4 (odo:make-variable 'real :name :e4 :uncontrollable-p t))
        (e5 (odo:make-variable 'real :name :e5)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp e4)
    (odo:state-space-add! csp e5)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 0 :upper-bound 2)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e3 e4
                                           :lower-bound 0 :upper-bound 3)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e4 e2
                                           :lower-bound -1 :upper-bound 3)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e5 e2
                                           :lower-bound 2 :upper-bound 4)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-morris-bug
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2 :uncontrollable-p t))
        (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t))
        (e4 (odo:make-variable 'real :name :e4)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp e4)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 0 :upper-bound 1)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 0 :upper-bound 1)
                          :contingent-p t))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e4
                                           :lower-bound 0 :upper-bound 0)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e3 e4
                                           :lower-bound 0 :upper-bound 0)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (null sol)))))

(test dc-controllable
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3 :uncontrollable-p t)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 0 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e3
                                           :lower-bound 0 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e3
                                           :lower-bound 0 :upper-bound 4)
                          :contingent-p t))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stnu-dynamic-controllability))
           (sol (next-solution solver)))
      (is (not (null sol))))))
