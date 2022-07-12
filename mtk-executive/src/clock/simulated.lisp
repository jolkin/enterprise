(in-package #:mtk-executive)

(defsection @mtk-executive-clock-simulated (:title "Simulated Clock")
  (simulated-clock class))

(defclass simulated-clock (clock)
  ((time
    :initarg :start-time
    :initform 0
    :accessor simulated-clock-time
    :documentation
    "The wall time of this clock."))
  (:documentation
   "A simulated clock. Time does not progress until sleeping, then it
progresses instantly and no sleep actually occurs.

WARNING: This clock currently has serious issues if multiple threads are using
it simultaneously. It is not recommended to use it until those challenges can
be addressed."))

(defmethod clock-timestamp ((clock simulated-clock))
  (multiple-value-bind (secs frac) (floor (simulated-clock-time clock))
    (local-time:unix-to-timestamp secs :nsec (floor (* 1000000000 frac)))))

(defmethod clock-sleep ((clock simulated-clock) seconds)
  (incf (simulated-clock-time clock) seconds)
  nil)
