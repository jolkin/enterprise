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

(defun make-dispatcher (clock vdc-stnu &key (optimistic nil) (verbose nil) (tolerance 0.5))
  "Make a dispatcher with a simulated clock and no driver"
  (let* ((mailbox (safe-queue:make-mailbox))
         (scheduler (make-instance 'sched:dynamic-scheduler
                                   :vdc-stnu vdc-stnu
                                   :tolerance tolerance
                                   :verbose verbose))
         (dynamic-dispatcher (make-instance 'disp:benchmarking-dynamic-dispatcher
                                            :scheduler scheduler
                                            :clock clock
                                            :mailbox mailbox
                                            :optimistic optimistic
                                            :tolerance tolerance
                                            :epsilon 0
                                            :verbose verbose)))
    dynamic-dispatcher))

(defun find-vdc-stnu (num-activities num-astronauts &key (early nil))
  "Keep generating installation STNUs of a given size until a controllable one is found"
  (let (vdc-stnu
        possible-observations)
    (loop :until (multiple-value-bind (maybe-vdc-stnu controllable-p maybe-possible-observations)
                     (make-random-installation-stnu num-activities num-astronauts early)
                   (when controllable-p
                     (setf vdc-stnu maybe-vdc-stnu)
                     (setf possible-observations maybe-possible-observations))
                   controllable-p))
    (values vdc-stnu possible-observations)))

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
                                                            :sleep-duration 0.25)))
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

(defun dynamic-scheduling-with-observations ()
  "Runtime of normal scheduling with observatons"
  (let* ((results (list (list "N" "K" "Samples" "Avg Runtime" "Max Runtime" "Total Runtime" "Std Dev" "Makespan")))
         (max-i 1)
         (max-j 2)
         (results-lock (bt:make-lock))
         (completed 0)
         (csv-name (make-pathname
                    :directory '(:relative "data")
                    :name (format nil "observations-~Dx~D-~D.csv" max-i max-j (yyyymmddhhmmss))))
         (is-confirm-re (ppcre:create-scanner "^Confirm:\d:\d$")))
    (loop :for i :from 1 :upto max-i :do
      (loop :for j :from 1 :upto max-j :do
        (bt:make-thread
         (lambda ()
           (let* ((my-i i)
                  (my-j j)
                  (timer (benchmark:make-timer))
                  (N (+ 2 (* 6 my-i my-j))) ; 4 events per activity + 2 normalized lower bounds + all:start + all:end
                  (K (* 2 my-i my-j)) ; 2 ctg events per activity
                  makespan
                  completed-run-p)

             (loop :until completed-run-p
                   :do (handler-case
                           (multiple-value-bind (vdc-stnu possible-observations) (find-vdc-stnu my-i my-j)
                             (format t "Found ~Dx~D STNU~%" my-i my-j)

                             (let* ((clock (exec:make-clock (list :simulated-clock
                                                                  :sleep-duration 0.25)))
                                    (start-timestamp (exec:clock-timestamp clock))
                                    (dynamic-dispatcher (make-dispatcher clock vdc-stnu :verbose nil))
                                    (already-triggered-obs))
                               (setf (disp::observe-event-timer-of dynamic-dispatcher) timer)

                               ;; (sched:print-stnus (disp::scheduler-of dynamic-dispatcher))

                               ;; buffer contingent events to cause optimistic rescheduling
                               (flet ((trigger-optimistic-rescheduling ()
                                        ;; (when already-triggered-early-obs
                                        ;;   (return-from trigger-optimistic-rescheduling t))

                                        (let* ((observations (map 'list #'first
                                                                  (disp:observations-of dynamic-dispatcher)))
                                               (obs-triggers (alex:hash-table-keys possible-observations))
                                               ;; get all "install" events that are able to trigger
                                               ;; an observation, have been executed, and have not
                                               ;; already been used to trigger an execution
                                               (ready-install-events (set-difference
                                                                      (intersection observations obs-triggers :test #'equal)
                                                                      already-triggered-obs :test #'equal))
                                               (from-event-id (first ready-install-events)))

                                          ;; (format t "BENCH: Event to observe: ~A (+~A)~%"
                                          ;;         from-event-id (if (not (null from-event-id))
                                          ;;                           (second (gethash from-event-id possible-observations))
                                          ;;                           "n/a"))

                                          (when (not (null from-event-id))
                                            (destructuring-bind (to-event-id time-delta)
                                                (gethash from-event-id possible-observations)
                                              (let* ((elapsed-time (exec::simulated-clock-time clock))
                                                     (event-ctg (list from-event-id nil)) ; we're always looking for a free event before the contingent event we want to observe
                                                     (commitment (gethash event-ctg (disp::commitments dynamic-dispatcher)))
                                                     (from-event-execution-time
                                                       ;; after execution, the commitment should be (lb ub) where lb=ub
                                                       (first commitment))
                                                     (obs-elapsed-time (+ from-event-execution-time time-delta)))

                                                ;; (format t "BENCH: T=~D~%" elapsed-time)

                                                (when (= elapsed-time obs-elapsed-time)
                                                  (format t "BENCH: Attempting observation of ~A at ~A = ~A after ~A~%"
                                                          to-event-id obs-elapsed-time time-delta commitment)
                                                  (when (disp:observe-event! dynamic-dispatcher to-event-id)
                                                    (setf already-triggered-obs
                                                          (append already-triggered-obs (list from-event-id)))))
                                                ))))

                                        ;; tell the clock it can keep running
                                        t))
                                 (exec:register-tick clock #'trigger-optimistic-rescheduling))

                               (exec:start-ticking clock)
                               (loop :until (disp:done-p dynamic-dispatcher))
                               (setf makespan (exec::simulated-clock-time clock))
                               (setf completed-run-p t)
                               (exec:stop-ticking clock)))

                         (error (e) (values "Try again" e))))

             (benchmark:do-metrics (metric timer)
               (when (equal (type-of metric) 'benchmark:user-run-time)

                 (let ((new-row (list
                                 (list N K
                                       (benchmark:sample-size metric)
                                       (format nil "~f" (benchmark:compute :average metric))
                                       (format nil "~f" (benchmark:compute :maximum metric))
                                       (format nil "~f" (benchmark:compute :total metric))
                                       (format nil "~f" (benchmark:compute :deviation metric))
                                       makespan))))

                   (bt:with-lock-held (results-lock)
                     (setf results (append results new-row))
                     (incf completed)
                     (format t "Completed: ~D/~D~%" completed (* max-i max-j)))))))))))

    (loop :until (equal completed (* max-i max-j)))
    (print results)
    (cl-csv:write-csv results :stream csv-name)))

(defun dynamic-scheduling-with-early-observations-buffering ()
  "Runtime of normal scheduling with observatons"
  (let* ((results (list (list "N" "K" "Samples" "Avg Runtime" "Max Runtime" "Total Runtime" "Std Dev" "Makespan")))
         (max-i 6)
         (max-j 6)
         (results-lock (bt:make-lock))
         (completed 0)
         (csv-name (make-pathname
                    :directory '(:relative "data")
                    :name (format nil "early-observations-buffering-~Dx~D-~D.csv"
                                  max-i max-j (yyyymmddhhmmss))))
         (is-confirm-re (ppcre:create-scanner "^Confirm:\d:\d$")))
    (loop :for i :from 1 :upto max-i :do
      (loop :for j :from 1 :upto max-j :do
        (bt:make-thread
         (lambda ()
           (let* ((my-i i)
                  (my-j j)
                  (timer (benchmark:make-timer))
                  (N (+ 2 (* 6 my-i my-j))) ; 4 events per activity + 2 normalized lower bounds + all:start + all:end
                  (K (* 2 my-i my-j)) ; 2 ctg events per activity
                  makespan
                  completed-run-p)

             (loop :until completed-run-p
                   :do (handler-case
                           (multiple-value-bind (vdc-stnu possible-observations)
                               (find-vdc-stnu my-i my-j :early t)
                             (format t "Found ~Dx~D STNU~%" my-i my-j)

                             (let* ((clock (exec:make-clock (list :simulated-clock
                                                                  :sleep-duration 1)))
                                    (start-timestamp (exec:clock-timestamp clock))
                                    (dynamic-dispatcher (make-dispatcher clock vdc-stnu
                                                                         :tolerance 0
                                                                         :verbose nil))
                                    (already-triggered-obs))
                               (setf (disp::observe-event-timer-of dynamic-dispatcher) timer)

                               ;; (sched:print-stnus (disp::scheduler-of dynamic-dispatcher))

                               ;; buffer contingent events to cause optimistic rescheduling
                               (flet ((trigger-optimistic-rescheduling ()
                                        ;; (when already-triggered-early-obs
                                        ;;   (return-from trigger-optimistic-rescheduling t))

                                        (let* ((observations (map 'list #'first
                                                                  (disp:observations-of dynamic-dispatcher)))
                                               (obs-triggers (alex:hash-table-keys possible-observations))
                                               ;; get all "install" events that are able to trigger
                                               ;; an observation, have been executed, and have not
                                               ;; already been used to trigger an execution
                                               (ready-install-events (set-difference
                                                                      (intersection observations obs-triggers :test #'equal)
                                                                      already-triggered-obs :test #'equal))
                                               (from-event-id (first ready-install-events)))

                                          (when (not (null from-event-id))
                                            (destructuring-bind (to-event-id time-delta)
                                                (gethash from-event-id possible-observations)
                                              (let* ((elapsed-time (exec::simulated-clock-time clock))
                                                     (event-ctg (list from-event-id nil)) ; we're always looking for a free event before the contingent event we want to observe
                                                     (commitment (gethash event-ctg (disp::commitments dynamic-dispatcher)))
                                                     (from-event-execution-time
                                                       ;; after execution, the commitment should be (lb ub) where lb=ub
                                                       (first commitment))
                                                     (obs-elapsed-time (+ from-event-execution-time time-delta)))

                                                ;; (format t "BENCH: T=~D~%" elapsed-time)

                                                (when (= elapsed-time obs-elapsed-time)
                                                  (format t "BENCH: Attempting observation of ~A at ~A = ~A after ~A (~Ax~A)~%"
                                                          to-event-id obs-elapsed-time time-delta commitment my-i my-j)
                                                  (when (disp:observe-event! dynamic-dispatcher to-event-id)
                                                    (setf already-triggered-obs
                                                          (append already-triggered-obs (list from-event-id)))))
                                                ))))

                                        ;; tell the clock it can keep running
                                        t))
                                 (exec:register-tick clock #'trigger-optimistic-rescheduling))

                               (exec:start-ticking clock)
                               (loop :until (disp:done-p dynamic-dispatcher))
                               (setf makespan (exec::simulated-clock-time clock))
                               (setf completed-run-p t)
                               (exec:stop-ticking clock)))

                         (error (e) (progn (format t "Something went wrong: ~A~%~%~%" e) (values "Try again" e)))))

             (benchmark:do-metrics (metric timer)
               (when (equal (type-of metric) 'benchmark:user-run-time)

                 (let ((new-row (list
                                 (list N K
                                       (benchmark:sample-size metric)
                                       (format nil "~f" (benchmark:compute :average metric))
                                       (format nil "~f" (benchmark:compute :maximum metric))
                                       (format nil "~f" (benchmark:compute :total metric))
                                       (format nil "~f" (benchmark:compute :deviation metric))
                                       makespan))))

                   (bt:with-lock-held (results-lock)
                     (setf results (append results new-row))
                     (incf completed)
                     (format t "Completed: ~D/~D~%" completed (* max-i max-j)))))))))
            ))

    (loop :until (equal completed (* max-i max-j)))
    (print results)
    (cl-csv:write-csv results :stream csv-name)))

(defun dynamic-scheduling-with-early-observations-opt-resched ()
  "Runtime of normal scheduling with observatons"
  (let* ((results (list (list "N" "K" "Samples" "Avg Runtime" "Max Runtime" "Total Runtime" "Std Dev" "Makespan")))
         (max-i 5)
         (max-j 5)
         (results-lock (bt:make-lock))
         (completed 0)
         (csv-name (make-pathname
                    :directory '(:relative "data")
                    :name (format nil "early-observations-buffering-~Dx~D-~D.csv"
                                  max-i max-j (yyyymmddhhmmss))))
         (is-confirm-re (ppcre:create-scanner "^Confirm:\d:\d$")))
    (loop :for i :from 1 :upto max-i :do
      (loop :for j :from 1 :upto max-j :do
        (bt:make-thread
         (lambda ()
           (let* ((my-i i)
                  (my-j j)
                  (timer (benchmark:make-timer))
                  (N (+ 2 (* 6 my-i my-j))) ; 4 events per activity + 2 normalized lower bounds + all:start + all:end
                  (K (* 2 my-i my-j)) ; 2 ctg events per activity
                  makespan
                  completed-run-p)

             (loop :until completed-run-p
                   :do (handler-case
                           (multiple-value-bind (vdc-stnu possible-observations)
                               (find-vdc-stnu my-i my-j :early t)
                             (format t "Found ~Dx~D STNU~%" my-i my-j)

                             (let* ((clock (exec:make-clock (list :simulated-clock
                                                                  :sleep-duration 1)))
                                    (start-timestamp (exec:clock-timestamp clock))
                                    (dynamic-dispatcher (make-dispatcher clock vdc-stnu
                                                                         :tolerance 0
                                                                         :optimistic t
                                                                         :verbose nil))
                                    (already-triggered-obs))
                               (setf (disp::observe-event-timer-of dynamic-dispatcher) timer)

                               ;; (sched:print-stnus (disp::scheduler-of dynamic-dispatcher))

                               ;; buffer contingent events to cause optimistic rescheduling
                               (flet ((trigger-optimistic-rescheduling ()
                                        ;; (when already-triggered-early-obs
                                        ;;   (return-from trigger-optimistic-rescheduling t))

                                        (let* ((observations (map 'list #'first
                                                                  (disp:observations-of dynamic-dispatcher)))
                                               (obs-triggers (alex:hash-table-keys possible-observations))
                                               ;; get all "install" events that are able to trigger
                                               ;; an observation, have been executed, and have not
                                               ;; already been used to trigger an execution
                                               (ready-install-events (set-difference
                                                                      (intersection observations obs-triggers :test #'equal)
                                                                      already-triggered-obs :test #'equal))
                                               (from-event-id (first ready-install-events)))

                                          (when (not (null from-event-id))
                                            (destructuring-bind (to-event-id time-delta)
                                                (gethash from-event-id possible-observations)
                                              (let* ((elapsed-time (exec::simulated-clock-time clock))
                                                     (event-ctg (list from-event-id nil)) ; we're always looking for a free event before the contingent event we want to observe
                                                     (commitment (gethash event-ctg (disp::commitments dynamic-dispatcher)))
                                                     (from-event-execution-time
                                                       ;; after execution, the commitment should be (lb ub) where lb=ub
                                                       (first commitment))
                                                     (obs-elapsed-time (+ from-event-execution-time time-delta)))

                                                ;; (format t "BENCH: T=~D~%" elapsed-time)

                                                (when (= elapsed-time obs-elapsed-time)
                                                  (format t "BENCH: Attempting observation of ~A at ~A = ~A after ~A (~Ax~A)~%"
                                                          to-event-id obs-elapsed-time time-delta commitment my-i my-j)
                                                  (when (disp:observe-event! dynamic-dispatcher to-event-id)
                                                    (setf already-triggered-obs
                                                          (append already-triggered-obs (list from-event-id)))))
                                                ))))

                                        ;; tell the clock it can keep running
                                        t))
                                 (exec:register-tick clock #'trigger-optimistic-rescheduling))

                               (exec:start-ticking clock)
                               (loop :until (disp:done-p dynamic-dispatcher))
                               (setf makespan (exec::simulated-clock-time clock))
                               (setf completed-run-p t)
                               (exec:stop-ticking clock)))

                         (error (e) (progn (format t "Something went wrong: ~A~%~%~%" e) (values "Try again" e)))))

             (benchmark:do-metrics (metric timer)
               (when (equal (type-of metric) 'benchmark:user-run-time)

                 (let ((new-row (list
                                 (list N K
                                       (benchmark:sample-size metric)
                                       (format nil "~f" (benchmark:compute :average metric))
                                       (format nil "~f" (benchmark:compute :maximum metric))
                                       (format nil "~f" (benchmark:compute :total metric))
                                       (format nil "~f" (benchmark:compute :deviation metric))
                                       makespan))))

                   (bt:with-lock-held (results-lock)
                     (setf results (append results new-row))
                     (incf completed)
                     (format t "Completed: ~D/~D~%" completed (* max-i max-j)))))))))
            ))

    (loop :until (equal completed (* max-i max-j)))
    (print results)
    (cl-csv:write-csv results :stream csv-name)))

;; (1/4) N (N + 1)^2

(defun dynamic-scheduling ()
  ;; (dynamic-scheduling-1)
  ;; (dynamic-scheduling-with-observations)
  ;; (dynamic-scheduling-with-early-observations-buffering)
  ;; (dynamic-scheduling-with-mixed-observations)
  (dynamic-scheduling-with-early-observations-opt-resched)
  )
