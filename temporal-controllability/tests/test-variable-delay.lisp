(in-package :temporal-controllability/test)
(in-suite :temporal-controllability/variable-delay)

(test variable-delay-too-wide ()
  ; Tests Lemma 3 from the paper
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 0 :upper-bound 20 :min-observation-delay 0 :max-observation-delay 20)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 0 :upper-bound 10)
    (is (not (variable-delay-controllable? stnu)))))

(test variable-delay-possibly-no-info ()
  ; Tests Lemma 2 from the paper
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 0 :upper-bound 20 :min-observation-delay 0 :max-observation-delay +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 0 :upper-bound 10)
    (is (not (variable-delay-controllable? stnu)))))
