(in-package #:mtk-executive)

(defsection @mtk-executive-clock-scaled-wall-clock (:title "Scaled wall clock")
  (scaled-wall-clock class))

(defclass scaled-wall-clock (scaled-clock wall-clock)
  ()
  (:documentation
   "A wall clock that is scaled by a constant factor once it starts."))
