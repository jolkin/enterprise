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
  (let* ((results (list (list "N" "K" "Avg Runtime" "Max Runtime" "Total Runtime" "Std Dev")))
         (max-i 8)
         (max-j 8)
         (results-lock (bt:make-lock))
         (completed 0)
         (csv-name #p"schedule-update-tick-stats-8x8-v2.csv"))
    (loop :for i :from 1 :upto max-i :do
      (loop :for j :from 1 :upto max-j :do
        (bt:make-thread
         (lambda ()
           (let* ((my-i i)
                  (my-j j)
                  (timer (benchmark:make-timer))
                  (vdc-stnu (find-vdc-stnu my-i my-j))
                  (N (+ 2 (* 4 my-i my-j))) ; 4 events per activity + all:start + all:end
                  (K (* 2 my-i my-j))) ; 2 ctg events per activity
             (format t "Found ~Dx~D STNU~%" my-i my-j)
             (loop :repeat 1
                   :do (let* ((clock (exec:make-clock (list :simulated-clock
                                                            :sleep-duration 0.5)))
                              (dynamic-dispatcher (make-dispatcher clock vdc-stnu)))
                         (setf (disp::schedule-update-timer-of dynamic-dispatcher) timer)
                         (exec:start-ticking clock)
                         (loop :until (disp:done-p dynamic-dispatcher))
                         (exec:stop-ticking clock)))

             ;; TODO could make the constraints easier to satisfy for the purpose of benchmarking

             ;; in seconds
             (format t "---------------- ~D Activities, ~D Astronauts ---------------~%"
                     my-i my-j)
             (benchmark:report timer)

             (benchmark:do-metrics (metric timer)
               (when (equal (type-of metric) 'benchmark:user-run-time)

                 ;; (print (mapcar (lambda (a)
                 ;;                  (typecase a
                 ;;                    (symbol (format NIL "~a" a))
                 ;;                    (fixnum (format NIL "~d" a))
                 ;;                    (T (format NIL "~f" (benchmark:round-to a 9)))))
                 ;;                (benchmark:compute benchmark:*default-computations* metric)))

                 (let ((new-row (list
                                 (list N K
                                       (format nil "~f" (benchmark:compute :average metric))
                                       (format nil "~f" (benchmark:compute :maximum metric))
                                       (format nil "~f" (benchmark:compute :total metric))
                                       (format nil "~f" (benchmark:compute :deviation metric))))))
                   ;; (format t "~A~%" new-row)
                   (bt:with-lock-held (results-lock)
                     (setf results (append results new-row))
                     (incf completed)
                     (format t "Completed: ~D/~D" completed (* max-i max-j)))))))))))

    (loop :until (equal completed (* max-i max-j)))
    (cl-csv:write-csv results :stream csv-name)))

;; (1/4) N (N + 1)^2
