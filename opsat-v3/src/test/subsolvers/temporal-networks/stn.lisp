(uiop:define-package #:opsat-v3/test/subsolvers/temporal-networks/stn
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:anaphora)
  (:import-from #:odo))

(in-package :opsat-v3/test/subsolvers/temporal-networks/stn)

(def-suite :opsat-v3/subsolvers/temporal-networks/stn :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/stn)

(test interval-check
  "Lower bounds cannot exceed upper bounds."
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 10 :upper-bound 20)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e2 e3
                                           :lower-bound 10 :upper-bound 20)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 50 :upper-bound 10)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stn-consistency))
           (sol (next-solution solver)))
      (is (null sol)))))

(test two-events
  "Every two-event STN with lb <= ub is consistent."
  (for-all ((lb (gen-integer :min -500 :max 500))
            (ub (gen-integer :min -500 :max 500)
                (<= lb ub)))
    (let ((csp (odo:make-csp))
          (e1 (odo:make-variable 'real :name :e1))
          (e2 (odo:make-variable 'real :name :e2)))
      (odo:state-space-add! csp e1)
      (odo:state-space-add! csp e2)
      (odo:add-constraint! csp (odo:make-constraint
                            (odo:simple-temporal e1 e2
                                             :lower-bound lb :upper-bound ub)))
      (let* ((solver (make-csp-solver
                      csp
                      :constraint-system-description
                      *temporal-network-solving-constraint-system-description*
                      :temporal-network-solver :stn-consistency))
             (sol (next-solution solver)))
        (is (not (null sol)))))))

(test two-events-duplicate-constraints
  "STNs can handle duplicate constraints."
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 1 :upper-bound 2)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 1 :upper-bound 2)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stn-consistency))
           (sol (next-solution solver)))
      (is (not (null sol))))))

(test single-choice
  "This is a CSP encoding of a state plan with a single choice event
   that branches into four alternate sequences of activities. The chosen
   sequence must be schedulable within 40 and 60 minutes. This test
   checks that OpSAT can find all the valid choices."

  ;;  /-----------------------[40, 60]-----------------------\
  ;; o                                                        o
  ;;  \       a   0                 1                        /
  ;;   \     /---o---[30, 50]---o--o---[40, 70]---o---\     /
  ;;    \   / b   2                 3                  \   /
  ;;     \ /-----o---[10, 20]---o--o---[10, 15]---o-----\ /
  ;;      o   c   4                 5                    o
  ;;       \-----o---[30, 40]---o--o---[15, 30]---o-----/
  ;;        \ d   6                 7                  /
  ;;         \---o---[10, 25]---o--o---[20, 25]---o---/
  ;;
  ;; event names
  ;;   start, end
  ;;   choice, choice-start, choice-end
  ;;   activity-[n]-start, activity-[n]-end

  (let ((csp (odo:make-csp))
        (start (odo:make-variable 'real :name :start))
        (end (odo:make-variable 'real :name :end))
        (choice (odo:make-variable 'member :name :choice :members '(a b c d)))
        (choice-start (odo:make-variable 'real :name :choice-start))
        (choice-end (odo:make-variable 'real :name :choice-end))
        (activity-start (odo:make-variable-vector 8 'real :name :activity-start))
        (activity-end (odo:make-variable-vector 8 'real :name :activity-end)))
    (odo:state-space-add! csp start)
    (odo:state-space-add! csp end)
    (odo:state-space-add! csp choice)
    (odo:state-space-add! csp choice-start)
    (odo:state-space-add! csp choice-end)
    (odo:state-space-add! csp activity-start)
    (odo:state-space-add! csp activity-end)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal start end
                                           :lower-bound 40 :upper-bound 60)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal start choice-start
                                           :lower-bound 0 :upper-bound 0)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal choice-end end
                                           :lower-bound 0 :upper-bound 0)))
    ;; Set up routine for adding activity sequences.
    (flet ((add-sequence (c a1 a1-lb a1-ub a2 a2-lb a2-ub)
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal choice c)
                       (odo:simple-temporal
                        choice-start (elt activity-start a1)
                        :lower-bound 0 :upper-bound 0))))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal choice c)
                       (odo:simple-temporal
                        (elt activity-start a1) (elt activity-end a1)
                        :lower-bound a1-lb :upper-bound a1-ub))))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal choice c)
                       (odo:simple-temporal
                        (elt activity-end a1) (elt activity-start a2)
                        :lower-bound 0 :upper-bound 0))))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal choice c)
                       (odo:simple-temporal
                        (elt activity-start a2) (elt activity-end a2)
                        :lower-bound a2-lb :upper-bound a2-ub))))
             (odo:add-constraint!
              csp (odo:make-constraint
                   (odo:-> (odo:equal choice c)
                       (odo:simple-temporal
                        (elt activity-end a2) choice-end
                        :lower-bound 0 :upper-bound 0))))))
      ;; Add activity sequences.
      (add-sequence 'a 0 30 50 1 40 70)
      (add-sequence 'b 2 10 20 3 10 15)
      (add-sequence 'c 4 30 40 5 15 30)
      (add-sequence 'd 6 10 25 7 20 25))
    ;; Solve and check that only sequences C and D were found as solutions.
    (iter
      (with solver = (make-csp-solver
                      csp
                      :search-method :depth-first
                      :constraint-system-description
                      *temporal-network-solving-constraint-system-description*
                      :temporal-network-solver :stn-consistency))
      (for solution next (aif (next-solution solver) it (terminate)))
      (collect solution into all-solutions)
      (finally
        (is (= 2 (length all-solutions)))
        (flet ((get-choice (sol)
                 (odo:assigned-value (odo:state-space-get sol :choice))))
          (is (find 'c all-solutions :key #'get-choice))
          (is (find 'd all-solutions :key #'get-choice)))))))

;; Commenting out this test for now because it relies on OpSAT splitting on
;; variables in a specific order. This should get passed in as an annotation
;; on the input CSP under the key `:OPSAT/SPLIT-FUNCTION`.
;; (test
;;   "Add constraints systematically until the graph is fully connected. For
;;    the first n-1 constraints from event 0 to all other events, the graph is
;;    is consistent. Inconsistency results thereafter."
;;
;;   ;; We define vectors of n event variables and m pairing variables, where
;;   ;; m = n(n-1). When set to true, the pairing variables activate (imply)
;;   ;; their corresponding temporal constraint. We also make the negations of
;;   ;; pairing variables imply each other in sequence.
;;   ;;
;;   ;; p(0)   -> (0 1)
;;   ;; p(1)   -> (0 2)
;;   ;; ...
;;   ;; p(n-2) -> (0 n-1)
;;   ;; p(n-1) -> (1 0)
;;   ;; p(n)   -> (1 2)
;;   ;; p(n+1) -> (1 3)
;;   ;; ...
;;   ;;
;;   ;; ~p(0) -> ~p(1) -> ~p(2) -> ... -> ~p(m-1)
;;   ;;
;;   ;; The resulting search graph looks as follows, with m+1 leaves.
;;   ;;
;;   ;;           p0
;;   ;;         f/  \t -> (0 1)
;;   ;;         /    \
;;   ;;        p1    p1
;;   ;;      f/    f/  \t -> (0 2)
;;   ;;      /     /    \
;;   ;;     p2    p2    p2
;;   ;;   f/    f/    f/  \t -> (0 3)
;;   ;;   /     /     /    \
;;   ;;  p3    p3    p3    p3
;;   ;; ....  ....  ....  ....
;;
;;   (let* ((csp (odo:make-csp))
;;          (n 5)
;;          (m (* n (1- n)))
;;          (events (odo:make-variable-vector n 'real :name :events))
;;          (pairings (odo:make-variable-vector m 'boolean :name :pairings)))
;;     (odo:state-space-add! csp events)
;;     (odo:state-space-add! csp pairings)
;;     (let ((p-counter 0))
;;       (dotimes (i n)
;;         (dotimes (j n)
;;           (unless (= i j)
;;             (odo:add-constraint!
;;              csp (odo:make-constraint
;;                   (odo:-> (aref pairings p-counter)
;;                       (odo:simple-temporal (aref events i) (aref events j)
;;                                        :lower-bound 5 :upper-bound 10))))
;;             (incf p-counter)))))
;;     (dotimes (i (1- m))
;;       (odo:add-constraint!
;;        csp (odo:make-constraint (odo:-> (odo:not (aref pairings i))
;;                                 (odo:not (aref pairings (1+ i)))))))
;;     ;; (odo/model-api/csp::pprint-problem t csp)
;;     ;; Check that there exist only n solutions, where the first n pairings
;;     ;; variables get sequentially set to true. Note that the first solution
;;     ;; is a "throwaway", where all the pairing variables are false, so no
;;     ;; temporal constraints are activated. Note also that these checks
;;     ;; assume the solver selects boolean variables in order (p0 to pm) and
;;     ;; branches on them first false then true (see search graph above).
;;     (iter
;;       (with solver = (make-csp-solver
;;                       csp
;;                       :constraint-system-description
;;                       *temporal-network-solving-constraint-system-description*
;;                       :temporal-network-solver :stn-consistency))
;;       (for counter initially 0 then (incf counter))
;;       (for solution = (next-solution solver))
;;       (if solution
;;           (dotimes (i n)
;;             (print i)
;;             (if (< i counter)
;;                 (is-true (odo:assigned-value (odo:state-space-get solution `(:pairings ,i))))
;;                 (is-false (odo:assigned-value (odo:state-space-get solution `(:pairings ,i))))))
;;           (terminate))
;;       (finally (is (= counter n))))))

(test soft-simple-temporal
  "The subsolver can handle soft simple temporal constraints.
   10 - 5 + 10 <= 15
   50 - 35 <= 15"
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3))
        (r1 (odo:make-variable 'real :name :slack :min 5 :max 5)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp r1)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:soft-simple-temporal e1 e2
                                                :lower-bound 10 :upper-bound 20
                                                :lower-bound-slack r1)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:soft-simple-temporal e2 e3
                                                :lower-bound 10 :upper-bound 20
                                                :upper-bound-slack r1)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:soft-simple-temporal e1 e3
                                                :lower-bound 50 :upper-bound 15
                                                :lower-bound-slack 35)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stn-consistency))
           (sol (next-solution solver)))
      (is (not (null sol))))))

(test soft-simple-temporal-fail
  "The subsolver signals an error when slack variables are not determined in
   soft simple temporal constraints."
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3))
        (r1 (odo:make-variable 'real :name :slack :min 0 :max 5))
        (failed nil))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp r1)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:soft-simple-temporal e1 e2
                                                :lower-bound 10 :upper-bound 20
                                                :lower-bound-slack r1)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:soft-simple-temporal e2 e3
                                                :lower-bound 10 :upper-bound 20
                                                :upper-bound-slack r1)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:soft-simple-temporal e1 e3
                                                :lower-bound 50 :upper-bound 15
                                                :lower-bound-slack 35)))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stn-consistency)))
      (handler-case (next-solution solver)
        (error (c)
          (declare (ignore c))
          (setf failed t)))
      (is-true failed))))

(test reif-simple-temporal
  "The subsolver can handle a mix of reif and simple temporal constraints."
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (b1 (odo:make-variable 'boolean :name :b1)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp b1)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:-> b1
                              (odo:simple-temporal e1 e2
                                               :lower-bound 10 :upper-bound 9))))
    (let* ((solver (make-csp-solver
                    csp
                    :search-method :a-star
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stn-consistency))
           (sol (next-solution solver)))
      (is (eql (odo:assigned-value (odo:state-space-get sol :b1)) nil))
      ;; no more solutions
      (is (null (next-solution solver))))))

(test reif-soft-simple-temporal
  "The subsolver can handle a mix of reif and soft simple temporal constraints."
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3))
        (r1 (odo:make-variable 'real :name :slack :min 5 :max 5))
        ;;(b2 (odo:make-variable 'boolean :name :b2 :value t))
        (b1 (odo:make-variable 'boolean :name :b1 :value t)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp r1)
    (odo:state-space-add! csp b1)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:soft-simple-temporal e1 e2
                                                :lower-bound 10 :upper-bound 20
                                                :lower-bound-slack r1)))
    ;; TODO: reif does not handle right side being soft simple temporal
    ;; (odo:add-constraint! csp (odo:make-constraint
    ;;                       (odo:-> b2
    ;;                           (odo:soft-simple-temporal e1 e2
    ;;                                                 :lower-bound 10 :upper-bound 20
    ;;                                                 :lower-bound-slack r1))))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:soft-simple-temporal e2 e3
                                                :lower-bound 10 :upper-bound 20
                                                :upper-bound-slack r1)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:-> b1
                              (odo:simple-temporal e1 e3
                                               :lower-bound 10 :upper-bound 14))))
    (let* ((solver (make-csp-solver
                    csp
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stn-consistency))
           (sol (next-solution solver)))
      (is (null sol)))))

(test unsatisfied-non-stc-constraint-fail
  "The subsolver fails on other non-STC continuous constraints."
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (failed nil))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:linear-< (list 1 -1) (list e1 e2) 0)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 10 :upper-bound 20)))
    ;; (let* ((solver (make-csp-solver
    ;;                 csp
    ;;                 :constraint-system-description
    ;;                 *temporal-network-solving-constraint-system-description*
    ;;                 :temporal-network-solver :stn-consistency)))
    ;;   (handler-case (next-solution solver)
    ;;     (error (c)
    ;;       (declare (ignore c))
    ;;       (setf failed t)))
    ;;   (is-true failed))

    (handler-case (make-csp-solver
                   csp
                   :constraint-system-description
                   *temporal-network-solving-constraint-system-description*
                   :temporal-network-solver :stn-consistency)
      (error (c)
        (declare (ignore c))
        (setf failed t)))
    (is-true failed)))

(test satisfied-non-stc-constraint
  "The subsolver checks other non-STC continuous constraints."
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1 :min 2 :max 2))
        (e2 (odo:make-variable 'real :name :e2 :min 12 :max 12))
        (failed nil))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:linear-< (list 1 -1) (list e1 e2) 0)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 10 :upper-bound 20)))
    ;; (let* ((solver (make-csp-solver
    ;;                 csp
    ;;                 :constraint-system-description
    ;;                 *temporal-network-solving-constraint-system-description*
    ;;                 :temporal-network-solver :stn-consistency))
    ;;        (sol (next-solution solver)))
    ;;   (is (not (null sol))))

    (handler-case (make-csp-solver
                   csp
                   :constraint-system-description
                   *temporal-network-solving-constraint-system-description*
                   :temporal-network-solver :stn-consistency)
      (error (c)
        (declare (ignore c))
        (setf failed t)))
    (is-true failed)))

(test conflict-used
  "Conflicts get reported back to the search process."
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (e3 (odo:make-variable 'real :name :e3))
        (b1 (odo:make-variable 'boolean :name :b1))
        (b2 (odo:make-variable 'boolean :name :b2))
        (b3 (odo:make-variable 'boolean :name :b3)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp e3)
    (odo:state-space-add! csp b1)
    (odo:state-space-add! csp b2)
    (odo:state-space-add! csp b3)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:-> (odo:not b1)
                              (odo:simple-temporal e1 e2
                                               :lower-bound 10 :upper-bound 20))))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:-> (odo:not b2)
                              (odo:simple-temporal e1 e2
                                               :lower-bound 0 :upper-bound 9))))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:-> (odo:not b3)
                              (odo:simple-temporal e1 e3
                                               :lower-bound 10 :upper-bound 15))))
    (let* ((solver (make-csp-solver
                    csp
                    :search-method :a-star
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stn-consistency))
           ;; (print-sol #'(lambda (sol)
           ;;                (if sol
           ;;                    (format t "b1: ~A, b2: ~A, b3: ~A~%"
           ;;                            (odo:assigned-value (odo:state-space-get sol :b1))
           ;;                            (odo:assigned-value (odo:state-space-get sol :b2))
           ;;                            (odo:assigned-value (odo:state-space-get sol :b3)))
           ;;                    (format t "No more solution!~%"))))
           sol)
      (loop :for i :from 0 :to 5
         :do
         (setf sol (next-solution solver))
         (is (not (null sol)))
         ;; (funcall print-sol sol)
         (setf (opsat-v3/odo/csp-view::csp-view/default-view-type sol) :canonical)
         (let* ((constraints (odo:constraint-list sol)))
           ;; 6 is the canonicalized number of constraints in the beginning
           ;; after adding the conflict, it should be 7
           (assert (> (length constraints) 6))))
      (setf sol (next-solution solver))
      (is (null sol)))))

(test conflict-used-with-combinations
  "Conflict that cannot be resolved should be added to all candidates
as an infeasible constraint"
  (let ((csp (odo:make-csp))
        (e1 (odo:make-variable 'real :name :e1))
        (e2 (odo:make-variable 'real :name :e2))
        (b1 (odo:make-variable 'boolean :name :b1))
        (b2 (odo:make-variable 'boolean :name :b2)))
    (odo:state-space-add! csp e1)
    (odo:state-space-add! csp e2)
    (odo:state-space-add! csp b1)
    (odo:state-space-add! csp b2)
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 10 :upper-bound 20)))
    (odo:add-constraint! csp (odo:make-constraint
                          (odo:simple-temporal e1 e2
                                           :lower-bound 0 :upper-bound 9)))
    (let* ((solver (make-csp-solver
                    csp
                    :search-method :a-star
                    :constraint-system-description
                    *temporal-network-solving-constraint-system-description*
                    :temporal-network-solver :stn-consistency))
           (sol (next-solution solver)))
      (is (null sol))
      (is (= (opsat-v3/search/defs:searcher/num-nodes-expanded
                   (opsat-v3/csp-solver::csp-solver/search-tree solver))
                  2)))))
