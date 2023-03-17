(in-package #:rubato/tests/public)

(in-suite rubato/public/tn-checkers)

(def-test static/single-activity ()
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'static/single-activity))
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

  ;; Exercise the TN interface: Instantiate the consistency checker,
  ;; and call TN's consistency-checking generic function. Verify
  ;; "consistency".
  (setf (default-consistency-checker *test-pstn*) 'static-rubato-checker)
  (multiple-value-bind (satisfiedp conflict)
      (temporal-network-consistent-with-chance-constraint?
       (default-consistency-checker *test-pstn*) *test-cc*)
    (is-true satisfiedp)
    (is (null conflict)))

  ;; Verify "inconsistency" through the TN interface.
  (with-temporal-constraints (activity) *test-pstn*
    (setf (distribution-parameter activity :variance) (square 10)))
  (multiple-value-bind (satisfiedp conflict)
      (temporal-network-consistent-with-chance-constraint?
       (default-consistency-checker *test-pstn*) *test-cc*)
    (is-false satisfiedp)
    (is (not (null conflict)))))

(def-test dynamic/simple-deadline ()
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'dynamic/simple-deadline))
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


  ;; Exercise the TN interface: Instantiate the consistency checker,
  ;; and call TN's consistency-checking generic function. Verify
  ;; "inconsistency".
  (setf (default-consistency-checker *test-pstn*) 'dynamic-rubato-checker)
  (multiple-value-bind (satisfiedp conflict)
      (temporal-network-consistent-with-chance-constraint?
       (default-consistency-checker *test-pstn*) *test-cc*)
    (is-false satisfiedp)
    (is (not (null conflict))))

  ;; Verify "consistency" through the TN interface.
  (with-temporal-constraints (wait) *test-pstn*
    (setf (lower-bound wait) 15
          (upper-bound wait) 20))
  (multiple-value-bind (satisfiedp conflict)
      (temporal-network-consistent-with-chance-constraint?
       (default-consistency-checker *test-pstn*) *test-cc*)
    (is-true satisfiedp)
    (is (null conflict))))
