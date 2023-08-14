(in-package #:kirk-v2/dispatcher)

(defclass benchmarking-dynamic-dispatcher (dynamic-dispatcher)
  ((observe-event-timer
    :initarg :observe-event-timer
    :initform nil
    :accessor observe-event-timer-of
    :documentation "Optional benchmarking timer for observing events")
   (schedule-update-timer
    :initarg :schedule-update-timer
    :initform nil
    :accessor schedule-update-timer-of
    :documentation "Optional benchmarking timer for schedule updates")
   (tick-timer
    :initarg :tick-timer
    :initform nil
    :accessor tick-timer-of
    :documentation "Optional tick timer for schedule updates"))
  (:documentation
   "A dynamic dispatcher that runs with a simulated clock. Good for simulating a schedule without
    waiting for real time to elapse"))

(defmethod update-schedule! ((dispatcher benchmarking-dynamic-dispatcher) event-id elapsed-time)
  "Benchmark a schedule update"
  (let ((timer (schedule-update-timer-of dispatcher)))
    (if (not (null timer))
        ;; time it
        (benchmark:with-sampling (timer)
          (call-next-method))
        ;; don't time it
        (call-next-method))))

(defmethod observe-event! ((dispatcher benchmarking-dynamic-dispatcher) event-id)
  "Benchmark event observations"
  (let ((timer (observe-event-timer-of dispatcher)))
    (if (not (null timer))
        ;; time it
        (benchmark:with-sampling (timer)
          (call-next-method))
        ;; don't time it
        (call-next-method))))

(defmethod tick ((dispatcher benchmarking-dynamic-dispatcher) status)
  "Benchmark event observations"
  (let ((timer (tick-timer-of dispatcher)))
    (if (not (null timer))
        ;; time it
        (benchmark:with-sampling (timer)
          (call-next-method))
        ;; don't time it
        (call-next-method))))
