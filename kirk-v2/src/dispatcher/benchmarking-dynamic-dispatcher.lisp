(in-package #:kirk-v2/dispatcher)

(defclass benchmarking-dynamic-dispatcher (dynamic-dispatcher)
  ((tick-timer
    :initarg :tick-timer
    :initform nil
    :accessor tick-timer-of
    :documentation "Optional benchmarking timer for ticks")
   (schedule-update-timer
    :initarg :schedule-update-timer
    :initform nil
    :accessor schedule-update-timer-of
    :documentation "Optional benchmarking timer for schedule-updates"))
  (:documentation
   "A dynamic dispatcher that runs with a simulated clock. Good for simulating a schedule without
    waiting for real time to elapse"))

(defmethod tick :around ((dispatcher benchmarking-dynamic-dispatcher) status)
  "Benchmark a tick"
  (let ((timer (tick-timer-of dispatcher)))
    (if (not (null timer))
        ;; time it
        (benchmark:with-sampling (timer)
          (call-next-method))
        ;; don't time it
        (call-next-method))))
