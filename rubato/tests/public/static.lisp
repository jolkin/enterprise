(in-package #:rubato/tests/public)

(in-suite rubato/public/static)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; TEST BODIES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-test-body single-activity
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'single-activity))
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e2
                 :dist-type 'normal
                 :dist-parameters (list :mean 50 :variance (square 5))
                 :id 'activity)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e2 :to-event 'e3
                 :lower-bound 0 :upper-bound +inf+
                 :id 'wait)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e3
                 :lower-bound 0 :upper-bound 60
                 :id 'time-limit)
  (setf *test-cc* (make-instance 'chance-constraint
                                 :requirements *test-pstn*
                                 :max-prob-violation 0.05))

  ;; Initial cc-pSTN admits a static policy.
  (run-and-check-output t :policy-type :static)

  ;; Double the duration's sigma, and verify infeasibility.
  (with-temporal-constraints (activity) *test-pstn*
    (setf (distribution-parameter activity :variance) (square 10)))
  (run-and-check-output nil :policy-type :static))

(def-test-body two-activities
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'two-activities))
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e2
                 :dist-type 'normal
                 :dist-parameters (list :mean 15 :variance (square 5))
                 :id 'activity-1)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e2 :to-event 'e3
                 :lower-bound 0 :upper-bound +inf+
                 :id 'wait-1)
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'e3 :to-event 'e4
                 :dist-type 'normal
                 :dist-parameters (list :mean 25 :variance (square 5))
                 :id 'activity-2)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e4 :to-event 'e5
                 :lower-bound 0 :upper-bound +inf+
                 :id 'wait-2)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e5
                 :lower-bound 0 :upper-bound 60
                 :id 'time-limit)
  (setf *test-cc* (make-instance 'chance-constraint
                                 :requirements *test-pstn*
                                 :max-prob-violation 0.05))

  ;; Initial cc-pSTN admits a static policy.
  (run-and-check-output t :policy-type :static)

  ;; Double the first duration's sigma, and verify infeasibility.
  (with-temporal-constraints (activity-1) *test-pstn*
    (setf (distribution-parameter activity-1 :variance) (square 10)))
  (run-and-check-output nil :policy-type :static)

  ;; Now double only the second duration's sigma from the original pSTN,
  ;; and verify that it's also infeasible.
  (with-temporal-constraints (activity-1 activity-2) *test-pstn*
    (setf (distribution-parameter activity-1 :variance) (square 5)
          (distribution-parameter activity-2 :variance) (square 10)))
  (run-and-check-output nil :policy-type :static))

(def-test-body stochasticized/strong/simple
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'stochasticized/strong/simple))
  (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e2
                 :dist-type 'normal
                 :dist-parameters (list :mean 25 :variance (square 2.5))
                 :id 'activity)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e2 :to-event 'e3
                 :lower-bound 30 :upper-bound 40
                 :id 'wait)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :from-event 'e1 :to-event 'e3
                 :lower-bound 0 :upper-bound 60
                 :id 'time-limit)
  (setf *test-cc* (make-instance 'chance-constraint
                                 :requirements *test-pstn*
                                 :max-prob-violation 0.05))

  ;; Initial cc-pSTN admits a static policy.
  (run-and-check-output t :policy-type :static)

  ;; Double the duration's sigma, and verify infeasibility.
  (with-temporal-constraints (activity) *test-pstn*
    (setf (distribution-parameter activity :variance) (square 5)))
  (run-and-check-output nil :policy-type :static)

  ;; Reset the duration's sigma, but modify the wait as in `strong/
  ;; simple`. Verify infeasibility.
  (with-temporal-constraints (activity wait) *test-pstn*
    (setf (distribution-parameter activity :variance) (square 2.5)
          (lower-bound wait) 35
          (upper-bound wait) 50))
  (run-and-check-output nil :policy-type :static)
  (with-temporal-constraints (wait) *test-pstn*
    (setf (lower-bound wait) 25
          (upper-bound wait) 30))
  (run-and-check-output nil :policy-type :static))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; TEST REPLICATION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(make-tests-with-implementations (:monolithic-old :hierarchical))
