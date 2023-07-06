(in-package #:kirk-v2/dispatcher)

(defclass simulated-dispatcher (dynamic-dispatcher)
  ()
  (:documentation
   "A dynamic dispatcher that runs with a simulated clock. Good for simulating a schedule without
    waiting for real time to elapse"))

(defmethod tick-callback((dispatcher simulated-dispatcher) status)
  "Update the clock"
  (let ((clock (clock-of dispatcher)))
    (exec:clock-sleep clock 0.25)))
