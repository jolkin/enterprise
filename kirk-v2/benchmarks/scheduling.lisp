(in-package #:kirk-v2/benchmarks)

(defun dynamic-scheduling-1 ()
  "Test time to schedule satellite installation STNUs of growing sizes"
  (let (vdc-stnu)
    (loop :when (multiple-value-bind (maybe-vdc-stnu controllable-p)
                    (generate-xeva-parallel-install-stnu-with-random-links 5 5)
                  (when controllable-p
                    (setf vdc-stnu maybe-vdc-stnu))
                  controllable-p)
            :do (let* ((scheduler (make-instance 'sched:dynamic-scheduler :vdc-stnu vdc-stnu))
                       (timer (benchmark:make-timer)))

                  (loop :repeat 100
                        :do (benchmark:with-sampling (timer)
                              (tc:variable-delay-controllable? vdc-stnu)))

                  ;; in seconds
                  (benchmark:report timer)
                  (benchmark:do-metrics (metric timer)
                    (format t "~A Average: ~A~%" (class-of metric)
                            (benchmark:compute :average metric)))

                  (return-from dynamic-scheduling-1)))))
