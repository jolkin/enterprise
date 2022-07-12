(in-package #:mtk-executive)

(defsection @mtk-executive-clock-wall-clock (:title "Wall Clock")
  (wall-clock class))

(defclass wall-clock (clock)
  ()
  (:documentation
   "Standard wall clock. Uses unix time."))

(defmethod clock-timestamp ((clock wall-clock))
  (local-time:now))

(defmethod clock-sleep ((clock wall-clock) seconds)
  "Just use SLEEP."
  (sleep seconds))
