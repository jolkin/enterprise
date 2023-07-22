(in-package #:kirk-v2-tests)

(fiveam:def-suite :kirk-v2/dynamic-dispatching :in :kirk-v2)
(fiveam:in-suite :kirk-v2/dynamic-dispatching)

;;; a driver that we can inspect during dispatching

(defclass mock-driver (disp::dispatch-driver)
  ((history
    :initform (make-hash-table :test #'equal)
    :accessor history-of)
   (clock
    :initarg :clock
    :initform nil
    :accessor clock-of
    :documentation "A clock to play with"))
  (:documentation "A mock driver that recalls what was dispatched, can update the clock, and can run additional
                   callbacks"))

(defmethod disp:execute-now! ((driver mock-driver) (item disp::batch-dispatch-events))
  "Follow the dispatcher's expected behavior, update the clock, and run test callbacks"
  (let* ((clock (clock-of driver))
         ;; use the simulated-clock-time instead of clock-timestamp because we'll be using the
         ;; `:simulated-clock' in tests and it's easier to compare integers than timestamps
         (time (exec::simulated-clock-time clock))
         (events (disp::events-of item)))

    ;; track what events were executed by the driver for testing
    (loop :for event-id :in events
          :do (setf (gethash event-id (history-of driver)) time))

    (disp:confirm-execution! driver events)))


;;; test behavior of the dispatcher

(fiveam:def-test dynamic-dispatcher-tick ()
  ;; FIXME this test is broken. see commenting about not using clock:tick
  ;; test that each iteration of the dispatcher is doing what it should
  ;; we'll be stepping through the entire schedule of the coffee example

  (let* ((state-plan (kirk-v2-tests:make-coffee-state-plan "test morning coffee"))
         (clock (exec:make-clock :simulated-clock))
         (start-stamp (exec:clock-timestamp clock))
         (mailbox (safe-queue:make-mailbox))
         (driver (make-instance 'mock-driver :clock clock :mailbox mailbox))
         (dispatcher (make-instance 'disp:dynamic-dispatcher :plan state-plan
                                                             :epsilon 0 ; execute events at the exact RTED time
                                                             :tolerance 0
                                                             :driver driver
                                                             :clock clock
                                                             :verbose nil
                                                             :mailbox mailbox))

         ;; this is normally managed by `run-dispatcher', but making it here allows us to inspect
         ;; the behavior of `tick'
         (status (disp::make-dispatch-status)))

    ;; setting the dispatcher's start stamp would normally be handled by `run-dispatcher'
    (setf (disp::start-timestamp-of dispatcher) start-stamp)

    (is-false (gethash "COFFEE-START" (history-of driver))
             "COFFEE-START should not have been executed")

    ;; t=0
    (is-true (disp::tick dispatcher status)
             "The first tick should return that the dispatcher can continue")

    (is-true (equal (gethash "COFFEE-START" (history-of driver)) 0)
             "COFFEE-START should have been executed at 0")

    (is-true (equal (first (sched::rted-events (disp::dispatch-status-next-rted status)))
                    (list "COFFEE-START" nil))
             "The last decision should be waiting for a message confirming execution")

    ;; t=1
    (exec:clock-sleep clock 1)

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    ;; this is the last message we received
    (destructuring-bind (message-type &rest list-of-rteds)
        (disp::dispatch-status-message status)
      ;; FYI: list-of-rteds is
      ;; (list (list (list event-id noop) execution-time))
      (is-true (and (equal message-type :executed)
                    (equal (first (first (first list-of-rteds))) "COFFEE-START"))
               "A message should have been sent saying COFFEE-START was executed"))

    (is-true (equal (first (sched::rted-events (disp::dispatch-status-next-rted status)))
                    (list "++LOWER-COFFEE-READY-REWOL++" t))
             "The next decision should be waiting")

    ;; FIXME go back to the clock sleep and manual dispatch tick!
    ;; clock ticking uses a different status object!!!
    (loop :until (>= (exec::simulated-clock-time clock) 31)
          :do (progn
                (exec:tick clock)
                (exec:clock-sleep clock 1)))

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    (is-true (equal (gethash "++LOWER-COFFEE-READY-REWOL++" (disp::history-of dispatcher)) 30)
             "++LOWER-COFFEE-READY-REWOL++ should have been dispatched at 30")

    (is-false (gethash "++LOWER-COFFEE-READY-REWOL++" (history-of driver))
             "++LOWER-COFFEE-READY-REWOL++ is a noop and should not have reached the driver")


    ;; t=31
    (exec:clock-sleep clock 1)

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    (is-false (gethash "COFFEE-READY" (disp::history-of dispatcher))
              "COFFEE-READY should not have been dispatched")

    ;; we should be waiting for `COFFEE-READY'
    (let ((pending-ctg-events (disp:waiting? dispatcher)))
      (is-true (equal (length pending-ctg-events) 1)
               "We are waiting for one ctg event")
      (let* ((pending-ctg (first pending-ctg-events))
             (event-id (sched:pending-ctg-event-id pending-ctg))
             (lower (sched:pending-ctg-lower pending-ctg))
             (upper (sched:pending-ctg-upper pending-ctg)))
        (is-true (equal event-id "COFFEE-READY")
                 "We are waiting for `COFFEE-READY'")
        (is-true (equal lower 30)
                 (format nil "Lower bound of 30. Found: ~A~%" lower))
        (is-true (equal upper 35)
                 "Upper bound of 35")))

    (loop :until (>= (exec::simulated-clock-time clock) 36)
          :do (progn
                (exec:tick clock)
                (exec:clock-sleep clock 1)))

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    (is-true (equal (gethash "COFFEE-READY" (disp::history-of dispatcher)) 35)
             "COFFEE-READY should have been dispatched at 35")

    (is-false (gethash "COFFEE-READY" (history-of driver))
             "COFFEE-READY is a contingent event and should not have reached the driver")

    ;; t=50
    (loop :until (>= (exec::simulated-clock-time clock) 51)
          :do (progn
                (exec:tick clock)
                (exec:clock-sleep clock 1)))

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    ;; tick a second time at 50 because GET-COFFEE needs to be confirmed
    (disp::tick dispatcher status)

    (is-true (equal (gethash "GET-COFFEE" (disp::history-of dispatcher)) 50)
             "GET-COFFEE should have been dispatched at 50")

    (is-true (equal (gethash "GET-COFFEE" (history-of driver)) 50)
             "GET-COFFEE should have been executed at 50")

    ;; t=55
    (loop :until (>= (exec::simulated-clock-time clock) 56)
          :do (progn
                (exec:tick clock)
                (exec:clock-sleep clock 1)))

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    (is-true (equal (gethash "MEETING-START" (disp::history-of dispatcher)) 55)
             "MEETING-START should have been dispatched at 55")

    (is-true (equal (gethash "MEETING-START" (history-of driver)) 55)
             "MEETING-START should have been executed at 55")

    (is-false (disp::tick dispatcher status)
             "The dispatcher should be done")))

;; (fiveam:def-test dynamic-dispatcher-preempted-ctg-event ()
;;   ;; test that each iteration of the dispatcher is doing what it should

;;   (let* ((state-plan (kirk-v2-tests:make-coffee-state-plan "test morning coffee"))
;;          (clock (exec:make-clock :simulated-clock))
;;          (start-stamp (exec:clock-timestamp clock))
;;          (mailbox (safe-queue:make-mailbox))
;;          (dispatcher (make-instance 'disp:dynamic-dispatcher :plan state-plan
;;                                                              :epsilon 0 ; execute events at the exact RTED time
;;                                                              :tolerance 0
;;                                                              :driver nil
;;                                                              :clock clock
;;                                                              :mailbox mailbox
;;                                                              :verbose nil))
;;          (status (disp::make-dispatch-status)))

;;     (setf (disp::start-timestamp-of dispatcher) start-stamp)

;;     ;; t=0
;;     (is-true (disp::tick dispatcher status)
;;              "The first tick should return that the dispatcher can continue")

;;     ;; t=1
;;     (exec:clock-sleep clock 1)

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     ;; t=30
;;     (exec:clock-sleep clock 29)

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     ;; t=31
;;     (exec:clock-sleep clock 1)

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     ;; preempt the COFFEE-READY decision with an actual, observed contingent event

;;     ;; t=32
;;     (exec:clock-sleep clock 1)

;;     (disp:observe-event! dispatcher "COFFEE-READY")

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     ;; t=47
;;     (exec:clock-sleep clock 15)

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     ;; t=48
;;     (exec:clock-sleep clock 1)

;;     (disp::tick dispatcher status)

;;     (is-true (equal (gethash "GET-COFFEE" (disp::history-of dispatcher)) 47)
;;              "GET-COFFEE should have been dispatched at 47")

;;     ;; (is-true (equal (gethash "GET-COFFEE" (history-of driver)) 47)
;;     ;;          "GET-COFFEE should have been executed at 47")
;;     ))

(fiveam:def-test dynamic-dispatcher-buffer-early-ctg-event ()
  ;; test that each iteration of the dispatcher is doing what it should

  (let* ((state-plan (kirk-v2-tests:make-coffee-state-plan "test morning coffee"))
         (clock (exec:make-clock :simulated-clock))
         (start-stamp (exec:clock-timestamp clock))
         (mailbox (safe-queue:make-mailbox))
         (dispatcher (make-instance 'disp:dynamic-dispatcher :plan state-plan
                                                             :epsilon 0 ; execute events at the exact RTED time
                                                             :tolerance 0
                                                             :driver nil
                                                             :clock clock
                                                             :mailbox mailbox
                                                             :verbose nil))
         (status (disp::make-dispatch-status)))

    (setf (disp::start-timestamp-of dispatcher) start-stamp)

    ;; t=0
    (is-true (disp::tick dispatcher status)
             "The first tick should return that the dispatcher can continue")

    ;; t=1
    (exec:clock-sleep clock 1)

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    ;; t=25
    (exec:clock-sleep clock 24)

    ;; preempt ++LOWER-COFFEE-READY-REWOL++ and COFFEE-READY with an early ctg event
    (disp:observe-event! dispatcher "COFFEE-READY")

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    (is-false (gethash "++LOWER-COFFEE-READY-REWOL++" (disp::history-of dispatcher))
             "++LOWER-COFFEE-READY-REWOL++ should not have been executed")

    ;; t=30
    (exec:clock-sleep clock 5)

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    (is-true (equal (gethash "++LOWER-COFFEE-READY-REWOL++" (disp::history-of dispatcher)) 30)
             "++LOWER-COFFEE-READY-REWOL++ should have been scheduled at 30")

    (is-true (equal (gethash "COFFEE-READY" (disp::history-of dispatcher)) 30)
             "COFFEE-READY should have been observed at 30")

    ;; t=35
    (exec:clock-sleep clock 5)

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    ;; t=45
    (exec:clock-sleep clock 10)

    (is-true (disp::tick dispatcher status)
             "The dispatcher should be able to continue")

    (is-true (equal (gethash "GET-COFFEE" (disp::history-of dispatcher)) 45)
             "GET-COFFEE should have been dispatched at 45")

    ;; (is-true (equal (gethash "GET-COFFEE" (history-of driver)) 45)
    ;;          "GET-COFFEE should have been executed at 45")
    ))

;; (fiveam:def-test dynamic-dispatcher-optimistic-early-ctg-event ()
;;   ;; test that each iteration of the dispatcher is doing what it should when it tries to rewrite the STNU

;;   (let* ((state-plan (kirk-v2-tests:make-coffee-state-plan "test morning coffee"))
;;          (clock (exec:make-clock :simulated-clock))
;;          (start-stamp (exec:clock-timestamp clock))
;;          (mailbox (safe-queue:make-mailbox))
;;          (driver (make-instance 'mock-driver :clock clock :mailbox mailbox))
;;          (dispatcher (make-instance 'disp:dynamic-dispatcher :plan state-plan
;;                                                              :epsilon 0 ; execute events at the exact RTED time
;;                                                              :driver driver
;;                                                              :clock clock
;;                                                              :optimistic t
;;                                                              :mailbox mailbox))
;;                                                              ;; :verbose t))
;;          (status (disp::make-dispatch-status)))

;;     (setf (disp::start-timestamp-of dispatcher) start-stamp)

;;     ;; t=0
;;     (is-true (disp::tick dispatcher status)
;;              "The first tick should return that the dispatcher can continue")

;;     ;; t=1
;;     (exec:clock-sleep clock 1)

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     ;; t=25
;;     (exec:clock-sleep clock 24)

;;     ;; preempt ++LOWER-COFFEE-READY-REWOL++ and COFFEE-READY with an early ctg event
;;     (disp:observe-event! dispatcher "COFFEE-READY")

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     (is-true (equal (gethash "++LOWER-COFFEE-READY-REWOL++" (disp::history-of dispatcher)) 15)
;;              "++LOWER-COFFEE-READY-REWOL++ should have been scheduled at its lower bound")

;;     (is-true (equal (gethash "COFFEE-READY" (disp::history-of dispatcher)) 25)
;;              "COFFEE-READY should have been recorded at 25")

;;     ;; t=30
;;     (exec:clock-sleep clock 5)

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     ;; t=35
;;     (exec:clock-sleep clock 5)

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     ;; t=40
;;     (exec:clock-sleep clock 5)

;;     (is-true (disp::tick dispatcher status)
;;              "The dispatcher should be able to continue")

;;     (is-true (equal (gethash "GET-COFFEE" (disp::history-of dispatcher)) 40)
;;              "GET-COFFEE should have been dispatched at 40")

;;     (is-true (equal (gethash "GET-COFFEE" (history-of driver)) 40)
;;              "GET-COFFEE should have been executed at 40")))

(defun make-dispatcher (clock vdc-stnu &key (epsilon 0.5) (tolerance 0.5) (verbose nil))
  "Make a dispatcher with a simulated clock and driver that immediately confirms execution"
  (let* ((mailbox (safe-queue:make-mailbox))
         (scheduler (make-instance 'sched:dynamic-scheduler
                                   :vdc-stnu vdc-stnu
                                   :tolerance 0.5
                                   :verbose verbose))
         (dynamic-dispatcher (make-instance 'disp:benchmarking-dynamic-dispatcher
                                            :scheduler scheduler
                                            :driver nil
                                            :clock clock
                                            :mailbox mailbox
                                            :optimistic t
                                            :tolerance tolerance
                                            :epsilon epsilon
                                            :verbose verbose)))
    dynamic-dispatcher))

;; (fiveam:def-test dynamic-dispatcher-optimistic-rescheduling-deep-dive ()
;;   ;; test that each iteration of the dispatcher is doing what it should when it tries to rewrite the STNU

;;   (let* ((vdc-stnu (get-installation-stnu))
;;          (clock (exec:make-clock :simulated-clock))
;;          (dispatcher (make-dispatcher clock vdc-stnu))
;;          (start-stamp (exec:clock-timestamp clock))
;;          (status (disp::make-dispatch-status))
;;          (history (disp::history-of dispatcher)))

;;     (sched::print-stnus (disp::scheduler-of dispatcher))
;;     (maphash #'(lambda (event-ctg bounds)
;;                  (format t "~A in ~A~%" event-ctg bounds))
;;              (disp:commitments dispatcher))

;;     ;;; Useful for seeing nominal schedule
;;     ;; (exec:start-ticking clock)
;;     ;; (loop :until (disp:done-p dispatcher))
;;     ;; (exec:stop-ticking clock)
;;     ;;
;;     ;; (maphash #'(lambda (event-id time)
;;     ;;              (format t "~A at ~A~%" event-id time))
;;     ;;          (disp::history-of dispatcher))
;;     ;;
;;     ;;; Nominal Schedule
;;     ;; ALL:START at 0
;;     ;; Start:0:0 0
;;     ;; Start:1:0 0
;;     ;; ++LOWER-Traverse:1:0-REWOL++ 0
;;     ;; ++LOWER-Traverse:0:0-REWOL++ 0
;;     ;; Install:0:0 15
;;     ;; Traverse:1:0 15
;;     ;; Traverse:0:0 15
;;     ;; ++LOWER-Confirm:0:0-REWOL++ 20
;;     ;; Install:1:0 25
;;     ;; Start:0:1 25
;;     ;; Confirm:0:0 25
;;     ;; ++LOWER-Traverse:0:1-REWOL++ 25
;;     ;; ++LOWER-Confirm:1:0-REWOL++ 30
;;     ;; Start:1:1 35
;;     ;; ++LOWER-Traverse:1:1-REWOL++ 35
;;     ;; Confirm:1:0 35
;;     ;; Install:0:1 40
;;     ;; Traverse:0:1 40
;;     ;; ++LOWER-Confirm:0:1-REWOL++ 45
;;     ;; Install:1:1 50
;;     ;; Confirm:0:1 50
;;     ;; Traverse:1:1 50
;;     ;; ++LOWER-Confirm:1:1-REWOL++ 55
;;     ;; ALL:END at 60

;;     ;; t = 0
;;     (exec:tick clock)

;;     (is-true (exec::should-tick-p clock)
;;              "The dispatcher can continue after the first tick")

;;     (is-true (equal (hash-table-count history) 5)
;;              "First 5 events scheduled")

;;     (exec:set-clock-time clock 14)
;;     (exec:tick clock)

;;     (is-true (equal (hash-table-count history) 5)
;;              "No more events scheduled yet")

;;     (exec:set-clock-time clock 14.5)
;;     (exec:tick clock)

;;     (is-true (equal (hash-table-count history) 8)
;;              "Next 3 events scheduled b/c preempt is 0.5")

;;     (exec:set-clock-time clock 15)
;;     (exec:tick clock)

;;     (is-true (equal (hash-table-count history) 8)
;;              "Still at 8 events scheduled")

;;     (exec:set-clock-time clock 20)
;;     (exec:tick clock)

;;     (is-true (disp:observe-event! dispatcher "Confirm:0:0")
;;              "We can observe Confirm:0:0 early")

;;     (is-true (equal (hash-table-count history) 10)
;;              "Confirm:0:0 and lower normalized Confirm:0:0 scheduled")
;;     ))

(defmacro is-equal (received expected message)
  `(is-true (equal ,received ,expected)
    (format nil "~A: Expected ~A, received ~A" ,message ,expected ,received)))

(fiveam:def-test big-stnu ()
  (let* ((vdc-stnu (big-installation-stnu))
         (sleep-duration 1)
         (clock (exec:make-clock :simulated-clock))
         (dispatcher (make-dispatcher clock vdc-stnu
                                      :epsilon 0
                                      :verbose nil))
         (start-stamp (exec:clock-timestamp clock))
         (status (disp::make-dispatch-status))
         (history (disp::history-of dispatcher)))

    ;; t = 0
    (exec:tick clock)

    (is-equal (hash-table-count history) 2
              "Num first events scheduled")

    (loop :until (>= (exec::simulated-clock-time clock) 35)
          :do (progn
                (exec:clock-sleep clock sleep-duration)
                (exec:tick clock)))

    ;; (is-equal (exec::simulated-clock-time clock) 35
    ;;           "We've advanced to the right time")

    (is-equal (hash-table-count history) 19
              "Num events scheduled after the time jump")

    ;; t = 35
    (exec:tick clock)

    ;; t = 36
    (exec:clock-sleep clock 1)

    (exec:tick clock)
    (format t "TEST: observing Confirm:1:0 at 36~%")
    (disp:observe-event! dispatcher "Confirm:1:0")

    (loop :until (>= (exec::simulated-clock-time clock) 41)
          :do (progn
                (exec:tick clock)
                (exec:clock-sleep clock sleep-duration)))))

(fiveam:def-test small-stnu ()
  (let* ((vdc-stnu (small-installation-stnu))
         (sleep-duration 1)
         (clock (exec:make-clock :simulated-clock))
         (dispatcher (make-dispatcher clock vdc-stnu
                                      :epsilon 0
                                      :tolerance 0
                                      :verbose nil))
         (start-stamp (exec:clock-timestamp clock))
         (status (disp::make-dispatch-status))
         (history (disp::history-of dispatcher)))

    ;; t = 0
    (exec:tick clock)

    (is-equal (hash-table-count history) 3
              "Num first events scheduled")

    (loop :until (>= (exec::simulated-clock-time clock) 26)
          :do (progn
                (exec:clock-sleep clock sleep-duration)
                (exec:tick clock)))

    (is-equal (exec::simulated-clock-time clock) 24
              "We've advanced to the right time")

    (is-equal (hash-table-count history) 13
              "Num events scheduled after the time jump")))

(fiveam:def-test big-with-fast-fail ()
  (let* ((vdc-stnu (big-installation-fast-fail))
         (sleep-duration 1)
         (clock (exec:make-clock :simulated-clock))
         (dispatcher (make-dispatcher clock vdc-stnu
                                      :epsilon 0
                                      :tolerance 0
                                      :verbose t))
         (start-stamp (exec:clock-timestamp clock))
         (status (disp::make-dispatch-status))
         (history (disp::history-of dispatcher)))

    ;; t = 0
    (exec:tick clock)

    (is-equal (hash-table-count history) 3
              "Num first events scheduled")

    (loop :until (>= (exec::simulated-clock-time clock) 26)
          :do (progn
                (exec:clock-sleep clock sleep-duration)
                (exec:tick clock)))

    (is-equal (exec::simulated-clock-time clock) 26
              "We've advanced to the right time")

    (is-equal (hash-table-count history) 16
              "Num events scheduled after the time jump")

    (loop :until (>= (exec::simulated-clock-time clock) 27)
          :do (progn
                (exec:clock-sleep clock sleep-duration)
                (exec:tick clock)))

    ;; TODO no earthly idea why this eventually turns negative
    (format t "~%TEST: observing Confirm:1:0 at ~A~%" (exec::simulated-clock-time clock))
    (disp:observe-event! dispatcher "Confirm:1:0")

    (loop :until (>= (exec::simulated-clock-time clock) 41)
          :do (progn
                (exec:tick clock)
                (exec:clock-sleep clock sleep-duration)))

    ;; (print history)
    ))
