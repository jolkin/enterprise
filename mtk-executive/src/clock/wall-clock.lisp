(in-package #:mtk-executive)

(defsection @mtk-executive-clock-wall-clock (:title "Wall Clock")
  (wall-clock class))

(defclass wall-clock (clock)
  ((should-tick
    :initform t
    :accessor should-tick-p
    :documentation "Whether the clock should run tick callbacks"))
  (:documentation
   "Standard wall clock. Uses unix time."))

(defmethod clock-timestamp ((clock wall-clock))
  (local-time:now))

(defmethod clock-sleep ((clock wall-clock) seconds)
  "Just use SLEEP."
  (sleep seconds))

(defmethod start-ticking ((clock wall-clock))
  (setf (should-tick-p clock) t)
  (bt:make-thread (lambda ()
                    (loop :while (should-tick-p clock)
                          :do (tick clock)))))

(defmethod stop-ticking ((clock wall-clock))
  (setf (should-tick-p clock) nil))
