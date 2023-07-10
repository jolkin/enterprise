(in-package #:kirk-v2/benchmarks)

(defun benchmark-proof-of-concept ()
  "Test time to schedule satellite installation STNUs of growing sizes"

  (loop :for i :upto 5
        :do (loop for j :upto 5
                  :do (let (vdc-stnu)
                        (loop :until (multiple-value-bind (maybe-vdc-stnu controllable-p)
                                         (make-random-installation-stnu i j)
                                       (when controllable-p
                                         (setf vdc-stnu maybe-vdc-stnu))
                                       controllable-p))

                        (let* (;; (scheduler (make-instance 'sched:dynamic-scheduler :vdc-stnu vdc-stnu))
                               (timer (benchmark:make-timer)))

                          (loop :repeat 100
                                :do (benchmark:with-sampling (timer)
                                      (tc:variable-delay-controllable? vdc-stnu)))

                          ;; in seconds
                          (format t "REPORT ----------------~% ~D Astronauts, ~D Dishes~%" i j)
                          (benchmark:report timer)
                          ;; (benchmark:do-metrics (metric timer)
                          ;;   (format t "~A Average: ~A~%" (class-of metric)
                          ;;           (benchmark:compute :average metric)))
                          )))))

(defun make-dispatcher (clock vdc-stnu)
  "Make a dispatcher with a simulated clock and driver that immediately confirms execution"
  (let* ((mailbox (safe-queue:make-mailbox))
         (driver (make-instance 'disp:dispatch-driver
                                :clock clock
                                :mailbox mailbox))
         (scheduler (make-instance 'sched:dynamic-scheduler
                                   :vdc-stnu vdc-stnu
                                   :tolerance 0.5))
         (dynamic-dispatcher (make-instance 'disp:benchmarking-dynamic-dispatcher
                                            :scheduler scheduler
                                            :driver driver
                                            :clock clock
                                            :mailbox mailbox
                                            :optimistic t
                                            :tolerance 0.5
                                            :epsilon 0.5
                                            :verbose t)))

    dynamic-dispatcher))

(defun find-vdc-stnu (num-activities num-astronauts)
  "Keep generating installation STNUs of a given size until a controllable one is found"
  (let (vdc-stnu)
    (loop :until (multiple-value-bind (maybe-vdc-stnu controllable-p)
                     (make-random-installation-stnu num-activities num-astronauts)
                   (when controllable-p
                     (setf vdc-stnu maybe-vdc-stnu))
                   controllable-p))
    vdc-stnu))

(defun dynamic-scheduling-1 ()
  (let* ((csv-name #p"scheduling-tick-stats.csv")
         (results (list (list "Events" "Avg Runtime" "Max Runtime")))
         (stats (make-hash-table :test #'equal)))
    (loop :for i :from 1 :upto 5 :do
      (loop :for j :from 1 :upto 5 :do
        (let* ((timer (benchmark:make-timer))
               (vdc-stnu (find-vdc-stnu i j))
               (num-events (+ 2 (* 4 i j))) ; 4 events per activity
               (row ()))
          (format t "Found ~Dx~D STNU~%" i j)
          (loop :repeat 1
                :do (let* ((clock (exec:make-clock (list :simulated-clock
                                                         :sleep-duration 0.5)))
                           (dynamic-dispatcher (make-dispatcher clock vdc-stnu)))
                      (setf (disp::tick-timer-of dynamic-dispatcher) timer)
                      (exec:start-ticking clock)
                      (loop :until (disp:done-p dynamic-dispatcher))
                      (exec:stop-ticking clock)))

          ;; in seconds
          ;; (format t "REPORT ---------------- ~D Activities, ~D Astronauts ---------------~%" i j)
          ;; (benchmark:report timer)

          (benchmark:do-metrics (metric timer)
            (when (equal (type-of metric) 'benchmark:user-run-time)

              ;; (print (mapcar (lambda (a)
              ;;                  (typecase a
              ;;                    (symbol (format NIL "~a" a))
              ;;                    (fixnum (format NIL "~d" a))
              ;;                    (T (format NIL "~f" (benchmark:round-to a 9)))))
              ;;                (benchmark:compute benchmark:*default-computations* metric)))

              (format t "Average: ~f, Max ~f, stdev ~f~%"
                      (benchmark:compute :average metric)
                      (benchmark:compute :maximum metric)
                      (benchmark:compute :deviation metric)))))))))
