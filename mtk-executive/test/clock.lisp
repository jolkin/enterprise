(in-package #:mtk-executive-test)

(para:define-test simulated-clock-test
  (let ((clock (make-instance 'mtk-executive:simulated-clock)))
    (para:is equal 0 (exec::simulated-clock-time clock)
             "A simulated clock starts at 0")

    (exec:clock-sleep clock 10)

    (para:is equal 10 (exec::simulated-clock-time clock)
             "Clock should have slept exactly 10 seconds")))
