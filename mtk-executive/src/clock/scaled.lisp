(in-package #:mtk-executive)

(defsection @mtk-executive-clock-scaled (:title "Scaled Clock")
  "Helpers for scaling clocks."
  (scaled-clock class)

  (scale-of (reader scaled-clock))
  (start-time-of (reader scaled-clock)))

(defclass scaled-clock (clock)
  ((start-time
    :initarg :start-time
    :reader start-time-of
    :documentation
    "The value of the base clock where this clock started. If unbound, will be
set by first evaluation of CLOCK-TIMESTAMP.")
   (scale
    :initarg :scale
    :initform 2
    ;; TODO: Make this an accessor. Would require things with bordeaux threads
    ;; in case the scale factor is changed while another thread is sleeping.
    :reader scale-of
    :documentation
    "The scale factor of this clock."))
  (:documentation
   "A mixin to scale another clock implementation. The scaling
   factor (currently) must be constant."))

(defmethod clock-timestamp ((clock scaled-clock))
  (if (slot-boundp clock 'start-time)
      (let* ((next-stamp (call-next-method))
             (diff-seconds (truncate (local-time:timestamp-difference next-stamp (start-time-of clock))))
             (start-nsec (local-time:nsec-of (start-time-of clock)))
             (next-nsec (local-time:nsec-of next-stamp))
             (diff-nsec (if (>= next-nsec start-nsec)
                            (- next-nsec start-nsec)
                            (- 1000000000 (- start-nsec next-nsec)))))
        (incf diff-nsec (* 1000000000 diff-seconds))
        (local-time:timestamp+ next-stamp (* diff-nsec (scale-of clock)) :nsec))
      (setf (slot-value clock 'start-time) (call-next-method))))

(defmethod clock-sleep ((clock scaled-clock) seconds)
  (call-next-method clock (/ seconds (scale-of clock))))
