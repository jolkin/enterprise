(in-package #:rubato/tests/public)

(in-suite rubato/public/dynamic)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; HIERARCHICAL LEVEL 2 SRNC TEST
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun verify-clauses (given-clauses &rest expected-clauses)
  (iter
    (with remaining-clauses = (copy-tree given-clauses))
    (for clause in expected-clauses)
    (is-true (find clause remaining-clauses :test #'equal))
    (setf remaining-clauses
          (remove clause remaining-clauses :test #'equal :count 1))
    (finally (is (null remaining-clauses)))))

(def-test hierarchical/level-2-srnc ()
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'level-2-srnc-test))
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e2
                 :dist-type 'normal
                 :dist-parameters (list :mean 8.5 :variance (square 0.22))
                 :id 'activity1)
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e3
                 :dist-type 'normal
                 :dist-parameters (list :mean 7.5 :variance (square 0.22))
                 :id 'activity2)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e3 :to-event 'e2
                 :lower-bound 0 :upper-bound 2
                 :id 'coordination)
  (setf *test-cc* (make-instance 'chance-constraint
                                 :requirements *test-pstn*
                                 :max-prob-violation 0.05))

  ;; Reformulate the problem and call the Level 2 subroutine.
  (multiple-value-bind (ra-vars rcc stnu! ra-maps)
      (reformulate-problem *test-pstn* *test-cc*)
    (multiple-value-bind (status
                          assignment-ht policy
                          infeasible-constraints
                          srnc srnc-ra srnc-ra-res
                          nc-maps)
        (rubato/hierarchical::run-level-2-subroutine
         *test-pstn* ra-vars rcc nil stnu! ra-maps
         :policy-type :dynamic)
      (declare (ignore assignment-ht))
      (declare (ignore policy))
      (declare (ignore infeasible-constraints))
      (declare (ignore srnc))
      (declare (ignore nc-maps))

      ;; Define the linear expressions for the expected SRNC and its
      ;; extension subpaths.
      (with-temporal-constraints (activity1 activity2) *test-pstn*
        (with-slots (pstn<=>ra-vars) ra-maps
          (let* ((rv-1l (bimap/map-forward pstn<=>ra-vars `(,activity1 :lb)))
                 (rv-1u (bimap/map-forward pstn<=>ra-vars `(,activity1 :ub)))
                 (rv-2l (bimap/map-forward pstn<=>ra-vars `(,activity2 :lb)))
                 (rv-2u (bimap/map-forward pstn<=>ra-vars `(,activity2 :ub)))
                 (args-cycle `((:linear (,rv-2l ,rv-2u ,rv-1l ,rv-1u)
                                        (1 -1 1 -1))
                               -2))
                 (args-extpath-1 `((:linear (,rv-1u) (-1)) -2))
                 (args-extpath-2 `((:linear (,rv-2u) (-1)) 0)))

            ;; Check the SRNC's expression and resolution in the space of risk
            ;; allocations.
            (is (eql status :srnc-conflict))
            (is (eql (expression/operator srnc-ra) :and))
            (verify-clauses (expression/arguments srnc-ra)
                            `(:< ,@args-cycle)
                            `(:< ,@args-extpath-1)
                            `(:< ,@args-extpath-2))
            (is (eql (expression/operator srnc-ra-res) :or))
            (verify-clauses (expression/arguments srnc-ra-res)
                            `(:>= ,@args-cycle)
                            `(:>= ,@args-extpath-1)
                            `(:>= ,@args-extpath-2))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; TEST BODIES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-test-body stochasticized/dynamic/simple-deadline
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'stochasticized/dynamic/simple-deadline))
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e2
                 :dist-type 'normal
                 :dist-parameters (list :mean 25 :variance (square 2.5))
                 :id 'activity)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e2 :to-event 'e3
                 :lower-bound 30 :upper-bound 35
                 :id 'wait)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e3
                 :lower-bound 0 :upper-bound 50
                 :id 'deadline)
  (setf *test-cc* (make-instance 'chance-constraint
                                 :requirements *test-pstn*
                                 :max-prob-violation 0.05))

  ;; Initial cc-pSTN does not admit a dynamic policy.
  (run-and-check-output nil :policy-type :dynamic)

  ;; Lowering the wait's bounds fixes the problem.
  (with-temporal-constraints (wait) *test-pstn*
    (setf (lower-bound wait) 15
          (upper-bound wait) 20))
  (run-and-check-output t :policy-type :dynamic))

(def-test-body stochasticized/dynamic/two-activities
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'stochasticized/dynamic/two-activities))
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e2
                 :dist-type 'normal
                 :dist-parameters (list :mean 5.5 :variance (square 2.25))
                 :id 'activity1)
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e3
                 :dist-type 'normal
                 :dist-parameters (list :mean 4.5 :variance (square 1.75))
                 :id 'activity2)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e3 :to-event 'e2
                 :lower-bound 1 :upper-bound 2
                 :id 'coordination)
  (setf *test-cc* (make-instance 'chance-constraint
                                 :requirements *test-pstn*
                                 :max-prob-violation 0.05))

  ;; Initial cc-pSTN does not admit a dynamic policy.
  (run-and-check-output nil :policy-type :dynamic)

  ;; Tightening the activities' distributions allows the coordination to
  ;; be probabilistically satisfied.
  (with-temporal-constraints (activity1 activity2 coordination) *test-pstn*
    (setf (distribution-parameter activity1 :mean) 8.5
          (distribution-parameter activity1 :variance) (square 0.22)
          (distribution-parameter activity2 :mean) 7.5
          (distribution-parameter activity2 :variance) (square 0.22)
          (lower-bound coordination) 0))
  (run-and-check-output t :policy-type :dynamic))

(def-test-body stochasticized/dynamic/two-rovers
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'stochasticized/dynamic/two-rovers))
  ;; Rover 1.
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'start :to-event 'loc1
                 :lower-bound 1 :upper-bound 2
                 :id 'r1-trav1)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'loc1 :to-event 'loc3
                 :lower-bound 1 :upper-bound 2
                 :id 'r1-trav3)
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'loc3 :to-event 'loc3end
                 :dist-type 'normal
                 :dist-parameters (list :mean 4 :variance (square 1))
                 :id 'r1-search3)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'loc3end :to-event 'loc5
                 :lower-bound 2 :upper-bound 17
                 :id 'r1-trav5)
  ;; Rover 2.
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'start :to-event 'loc2
                 :lower-bound 3 :upper-bound 6
                 :id 'r2-trav2)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'loc2 :to-event 'loc4
                 :lower-bound 1 :upper-bound 11
                 :id 'r2-trav4)
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'loc4 :to-event 'loc4end
                 :dist-type 'normal
                 :dist-parameters (list :mean 3 :variance (square 0.5))
                 :id 'r2-search4)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'loc4end :to-event 'loc5
                 :lower-bound 1 :upper-bound 5
                 :id 'r2-trav5)
  ;; Chance constraint.
  (setf *test-cc* (make-instance 'chance-constraint
                                 :requirements *test-pstn*
                                 :max-prob-violation 0.10))

  ;; Initial cc-pSTN admits a dynamic policy.
  (run-and-check-output t :policy-type :dynamic)

  ;; Make rover 2's initial traversals have rigid durations, which
  ;; introduces an unavoidable SRNC.
  (with-temporal-constraints (r2-trav2 r2-trav4) *test-pstn*
    (setf (lower-bound r2-trav2) 1
          (upper-bound r2-trav2) 1
          (lower-bound r2-trav4) 1
          (upper-bound r2-trav4) 1))
  (run-and-check-output nil :policy-type :dynamic))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; TEST REPLICATION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(make-tests-with-implementations (:hierarchical))
