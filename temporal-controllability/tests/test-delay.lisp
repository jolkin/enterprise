(in-package :temporal-controllability/test)
(in-suite :temporal-controllability/delay)

(test delay-basic
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 0 :upper-bound 20 :min-observation-delay 100)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 0 :upper-bound 10)
    (multiple-value-bind (controllable-p conflict)
        (delay-controllable? stnu)
      (is-false controllable-p))))

(test delay-tiago-example-uncontrollable

  ;; e1 == e2 -- e3
  ;;             /
  ;;     e4 --- /

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))

    ;; Create and add three constraints to the network
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 0 :upper-bound 30 :min-observation-delay 15.1)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 20 :upper-bound 20)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e4 :to-event :e3
                   :lower-bound 5 :upper-bound 5)
    (multiple-value-bind (controllable-p conflict)
        (delay-controllable? stnu)
      (is-false controllable-p)
      (is-true conflict))))

(test delay-tiago-example-controllable

  ;; e1 == e2 -- e3
  ;;             /
  ;;     e4 --- /

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))

    ;; Create and add three constraints to the network
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 0 :upper-bound 30 :min-observation-delay 15)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 20 :upper-bound 20)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e4 :to-event :e3
                   :lower-bound 5 :upper-bound 5)
    (multiple-value-bind (controllable-p conflict)
        (delay-controllable? stnu)
      (is-true controllable-p))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tests to emulate dynamic controllability
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test delay-dc-test-basic-1

  ;; e1 == e2 -- e3
  ;;  \-------/

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 20 :upper-bound 30)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 40 :upper-bound 45)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e3
                   :lower-bound 0 :upper-bound 50)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-basic-2

  ;; e1 == e2 -- e3
  ;;  \-------/

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 5 :upper-bound 30)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 40 :upper-bound 45)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e3
                   :lower-bound 0 :upper-bound 50)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-basic-3

  ;;     e3
  ;;       \
  ;; e1 == e2

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 5 :upper-bound 30)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e3 :to-event :e2
                   :lower-bound 1 :upper-bound 1)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-basic-4

  ;; e1 == e2 -- e3 == e4 -- e5 == e6 -- e7
  ;;       \-----------------------------/

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 3 :upper-bound 1000000)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound -1 :upper-bound 100000)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e3 :to-event :e4
                   :lower-bound 1 :upper-bound 5.5)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e4 :to-event :e5
                   :lower-bound 0 :upper-bound 100000)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e5 :to-event :e6
                   :lower-bound 10 :upper-bound 14.5)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e6 :to-event :e7
                   :lower-bound 0 :upper-bound 100000)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e7
                   :lower-bound 5 :upper-bound 18)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-basic-5

  ;; e1 => e2 <- e3
  ;;  \=========>/

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 1 :upper-bound 10)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e3 :to-event :e2
                   :lower-bound 1 :upper-bound 2)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e3
                   :lower-bound 1 :upper-bound 8)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-basic-6

  ;; e1 => e2 <- e3
  ;;  \========>/

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 0 :upper-bound 10)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e3 :to-event :e2
                   :lower-bound 0 :upper-bound 2)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e3
                   :lower-bound 0 :upper-bound 8)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-basic-7

  ;; e1 => e2 <- e3
  ;;  \-------->/

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 1 :upper-bound 10)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e3 :to-event :e2
                   :lower-bound 1 :upper-bound 2)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e3
                   :lower-bound 1 :upper-bound 8)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-basic-8

  ;; e1 -- e2 -- e3
  ;;  \==========/

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 1 :upper-bound 8)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 1 :upper-bound 2)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e3
                   :lower-bound 1 :upper-bound 10)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-basic-9

  ;; e1 -- e2 -- e3 -- e4
  ;;  \     \          /
  ;;   \====e5        /
  ;;    \------------/

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e5
                   :lower-bound 0.6294 :upper-bound 18.8554)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 1 :upper-bound 100)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e5
                   :lower-bound 0 :upper-bound 100)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 1 :upper-bound 100)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e3 :to-event :e4
                   :lower-bound 1.5 :upper-bound 100)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e4
                   :lower-bound 0 :upper-bound 3.5)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-basic-10

  ;;  /-----\
  ;; e1 === e2
  ;;  \-----/

  ;; Tests to make sure multiple constraints over a single path don't mask
  ;; each other

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 3 :upper-bound 3.5)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 4 :upper-bound 6)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 2 :upper-bound 3.5)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-morris-bug

  ;; e1 == e2
  ;;  \\     \\
  ;;   e3 -- e4

  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 0 :upper-bound 1)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e3
                   :lower-bound 0 :upper-bound 1)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e4
                   :lower-bound 0 :upper-bound 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e3 :to-event :e4
                   :lower-bound 0 :upper-bound 0)
    (is (not (delay-controllable? stnu)))))

(test delay-dc-test-controllable-network
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 0 :upper-bound 2)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound 0 :upper-bound 2)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e3
                   :lower-bound 0 :upper-bound 4)
    (is (delay-controllable? stnu))))

(test delay-uncontrollable-example
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test1-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :e1 :to-event :e2
                   :lower-bound 20 :upper-bound 40 :min-observation-delay 40)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :e2 :to-event :e3
                   :lower-bound -1 :upper-bound 14)
    (is (not (delay-controllable? stnu)))))

;; make sure results are sane when there isn't observation delay
;; taken from:
;; https://gitlab.com/mit-mers/delay-stnu-benchmarks/-/blob/main/tests/delay_test.py
(test triangles1
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test-stn)))
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :b
                   :lower-bound 20 :upper-bound 40)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :b :to-event :c
                   :lower-bound 30 :upper-bound 45)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :c
                   :lower-bound 60 :upper-bound 75)
    (is (delay-controllable? stnu))))

(test triangles2
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test-stn)))
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :b
                   :lower-bound 30 :upper-bound 45)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :b :to-event :c
                   :lower-bound 20 :upper-bound 40)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :c
                   :lower-bound 60 :upper-bound 75)
    (is-false (delay-controllable? stnu))))

(test triangles3
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test-stn)))
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :b
                   :lower-bound 15 :upper-bound 30)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :b :to-event :c
                   :lower-bound 20 :upper-bound 40)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :c
                   :lower-bound 60 :upper-bound 75)
    (is-false (delay-controllable? stnu))))

(test L1
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :b
                   :lower-bound 20 :upper-bound 40
                   :min-observation-delay 20 :max-observation-delay 20)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :b :to-event :c
                   :lower-bound 30 :upper-bound 45)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :c
                   :lower-bound 60 :upper-bound 75)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :d :to-event :c
                   :lower-bound 15 :upper-bound 15)
    (is (delay-controllable? stnu))))

(test L2
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :b
                   :lower-bound 20 :upper-bound 40
                   :min-observation-delay 40 :max-observation-delay 40)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :b :to-event :c
                   :lower-bound 30 :upper-bound 45)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :c
                   :lower-bound 60 :upper-bound 75)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :d :to-event :c
                   :lower-bound 15 :upper-bound 15)
    (is-false (delay-controllable? stnu))))

;; Example from Bhargava 2019 about getting coffee
(test coffee
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test-stn)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :b
                   :lower-bound 15 :upper-bound 30
                   :min-observation-delay 15 :max-observation-delay 5)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :b :to-event :c
                   :lower-bound 20 :upper-bound 30)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :c :to-event :d
                   :lower-bound 5 :upper-bound 5)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a :to-event :d
                   :lower-bound 0 :upper-bound 60)
    (is (delay-controllable? stnu))))

;; Example from Bhargava, Pittman, Williams (in review) about putting up antennas during a spacewalk
(test xeva-construction
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :test-stn)))
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :all-start :to-event :all-end
                   :lower-bound 0 :upper-bound 50)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :all-start :to-event :a-1-1
                   :lower-bound 0 :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :all-start :to-event :a-2-1
                   :lower-bound 0 :upper-bound +inf+)

    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a-1-1 :to-event :b-1-1
                   :lower-bound 0 :upper-bound 15)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :b-1-1 :to-event :c-1-1
                   :lower-bound 0 :upper-bound 20
                   :min-observation-delay 0 :max-observation-delay 3)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :c-1-1 :to-event :b-2-1
                   :lower-bound 0 :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :c-1-1 :to-event :d-1-1
                   :lower-bound 10 :upper-bound 20)

    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :a-2-1 :to-event :b-2-1
                   :lower-bound 0 :upper-bound 15)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event :b-2-1 :to-event :c-2-1
                   :lower-bound 0 :upper-bound 20
                   :min-observation-delay 0 :max-observation-delay 3)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :c-2-1 :to-event :d-2-1
                   :lower-bound 10 :upper-bound 20)

    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :d-1-1 :to-event :all-end
                   :lower-bound 0 :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event :d-2-1 :to-event :all-end
                   :lower-bound 0 :upper-bound +inf+)

    (multiple-value-bind (controllable-p conflict)
        (delay-controllable? stnu)
      (is-true controllable-p))))
