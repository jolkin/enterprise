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

(defun yyyymmddhhmmss ()
  (multiple-value-bind
        (second minute hour day month year)
      (get-decoded-time)
    (format nil "~d~2,'0d~,'0d~2,'0d~2,'0d~2,'0d"
            year month day hour minute second)))

(defun make-dispatcher (clock vdc-stnu &key (verbose nil))
  "Make a dispatcher with a simulated clock and driver that immediately confirms execution"
  (let* ((mailbox (safe-queue:make-mailbox))
         (driver (make-instance 'disp:dispatch-driver
                                :clock clock
                                :mailbox mailbox))
         (scheduler (make-instance 'sched:dynamic-scheduler
                                   :vdc-stnu vdc-stnu
                                   :tolerance 0.5
                                   :verbose verbose))
         (dynamic-dispatcher (make-instance 'disp:benchmarking-dynamic-dispatcher
                                            :scheduler scheduler
                                            :driver driver
                                            :clock clock
                                            :mailbox mailbox
                                            :optimistic t
                                            :tolerance 0.5
                                            :epsilon 0.5
                                            :verbose verbose)))
    dynamic-dispatcher))

(defun find-vdc-stnu (num-activities num-astronauts)
  "Keep generating installation STNUs of a given size until a controllable one is found"
  (let (vdc-stnu
        early-observations)
    (loop :until (multiple-value-bind (maybe-vdc-stnu controllable-p maybe-early-observations)
                     (make-random-installation-stnu num-activities num-astronauts)
                   (when controllable-p
                     (setf vdc-stnu maybe-vdc-stnu)
                     (setf early-observations maybe-early-observations))
                   controllable-p))
    (values vdc-stnu early-observations)))

(defun dynamic-scheduling-1 ()
  (let* ((results (list (list "N" "K" "Avg Runtime" "Max Runtime" "Total Runtime" "Std Dev")))
         (max-i 8)
         (max-j 8)
         (results-lock (bt:make-lock))
         (completed 0)
         (csv-name (make-pathname
                    :name (format nil "schedule-update-tick-stats-~Dx~D-~D.csv" max-i max-j (yyyymmddhhmmss)))))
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

(defun dynamic-scheduling-2 ()
  "Runtime of optimistic rescheduling"
  (let* ((results (list (list "N" "K" "Samples" "Avg Runtime" "Max Runtime" "Total Runtime" "Std Dev")))
         (max-i 1)
         (max-j 1)
         (results-lock (bt:make-lock))
         (completed 0)
         (csv-name (make-pathname
                    :name (format nil "optimistic-rescheduling-stats-~Dx~D-~D.csv" max-i max-j (yyyymmddhhmmss))))
         (is-confirm-re (ppcre:create-scanner "^Confirm:\d:\d$")))
    (loop :for i :from 1 :upto max-i :do
      (loop :for j :from 1 :upto max-j :do
        ;; (bt:make-thread
         ;; (lambda ()
           (let* ((my-i i)
                  (my-j j)
                  (timer (benchmark:make-timer))
                  (N (+ 2 (* 6 my-i my-j))) ; 4 events per activity + 2 normalized lower bounds + all:start + all:end
                  (K (* 2 my-i my-j))) ; 2 ctg events per activity

             (multiple-value-bind (vdc-stnu early-observations) (find-vdc-stnu my-i my-j)
               (format t "Found ~Dx~D STNU~%" my-i my-j)

               (print early-obserations)

               (loop :repeat 1
                     :do (let* ((clock (exec:make-clock (list :simulated-clock
                                                              :sleep-duration 1)))
                                (start-timestamp (exec:clock-timestamp clock))
                                (dynamic-dispatcher (make-dispatcher clock vdc-stnu :verbose t))
                                (already-triggered-early-obs))
                           (setf (disp::observe-event-timer-of dynamic-dispatcher) timer)

                           ;; buffer contingent events to cause optimistic rescheduling
                           (flet ((trigger-optimistic-rescheduling ()

                                    ;; (print (disp::commitments dynamic-dispatcher))

                                    (let* ((elapsed-time (exec::simulated-clock-time clock))
                                           (history (disp::history-of dynamic-dispatcher))
                                           (executed-events (alex:hash-table-keys history))
                                           (early-obs-triggers (alex:hash-table-keys early-observations))
                                           ;; all "install" events that are able to trigger early
                                           ;; observation, have been executed, and have not already
                                           ;; been used to trigger early execution
                                           (ready-install-events (set-difference
                                                                  (intersection executed-events early-obs-triggers :test #'equal)
                                                                  already-triggered-early-obs :test #'equal)))

                                      ;; (format t "Executed events: '~A'~%Early obs triggers: '~A'~%already triggered early obs: '~A'~%"
                                      ;;         executed-events early-obs-triggers already-triggered-early-obs)
                                      (format t "Time: ~D, events: ~A~%" elapsed-time ready-install-events)
                                      ;; (loop :for evt :in ready-install-events :do
                                      ;;       (let ))
                                      (loop :for from-event-id :in ready-install-events :do
                                        (destructuring-bind (to-event-id time-delta) (gethash from-event-id early-observations)
                                          (let* ((event-ctg (list from-event-id nil)) ; we're always looking for a free event before the contingent event we want to observe early
                                                 (commitment (gethash event-ctg (disp::commitments dynamic-dispatcher)))
                                                 (from-event-execution-time
                                                   ;; after execution, the commitment should be (lb ub) where lb=ub
                                                   (first commitment))
                                                 (early-obs-elapsed-time (+ from-event-execution-time time-delta))
                                                 )
                                            (format t "BENCHMARK: Time delta: ~D, Commitment: ~A~%" time-delta commitment)
                                            (format t "BENCHMARK: Early obs time: ~A from ~A to ~A~%"
                                                    early-obs-elapsed-time from-event-id to-event-id)


                                            ;; TODO make the observation!
                                            )
                                          ))
                                      )
                                    ;; TODO check early observations. if event has been recorded, make observation
                                    ;; if prior event is executed and its delay-1 time units after its commitment, then observe ctg event

                                    ;; (disp:observe-event! dynamic-dispatcher ctg-event-id)

                                    ;; tell the clock it can keep running
                                    t))
                             (exec:register-tick clock #'trigger-optimistic-rescheduling))

                           (exec:start-ticking clock)
                           (loop :until (disp:done-p dynamic-dispatcher))
                           (exec:stop-ticking clock))))

             ;; in seconds
             (format t "---------------- ~D Activities, ~D Astronauts ---------------~%"
                     my-i my-j)
             (benchmark:report timer)

             (benchmark:do-metrics (metric timer)
               (when (equal (type-of metric) 'benchmark:user-run-time)

                 ;; TODO get total sample numbers too
                 (let ((new-row (list
                                 (list N K
                                       (benchmark:sample-size metric)
                                       (format nil "~f" (benchmark:compute :average metric))
                                       (format nil "~f" (benchmark:compute :maximum metric))
                                       (format nil "~f" (benchmark:compute :total metric))
                                       (format nil "~f" (benchmark:compute :deviation metric))))))

                   ;; (bt:with-lock-held (results-lock)
                     (setf results (append results new-row))
                     (incf completed)
                     (format t "Completed: ~D/~D~%" completed (* max-i max-j))))))))

    (loop :until (equal completed (* max-i max-j)))
    (cl-csv:write-csv results :stream csv-name)))

;; (1/4) N (N + 1)^2

(defun dynamic-scheduling ()
  ;; (dynamic-scheduling-1)
  (dynamic-scheduling-2))
