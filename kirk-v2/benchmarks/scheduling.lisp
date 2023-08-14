(in-package #:kirk-v2/benchmarks)

(defun append-to-csv-file (filepath data)
  "Append a line to a CSV file.

    - Filepath is a path to a file
    - Data is a list that can be stringified"
  (with-open-file (str filepath
                       :direction :output
                       :if-exists :append
                       :if-does-not-exist :create)
    (format str "~{~A~^,~}~%" data)))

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

(defun get-stnu-and-print ()
  (let ((num-activities 2)
        (num-ev 3))
    (multiple-value-bind (vdc-stnu possible-observations) (find-vdc-stnu num-activities num-ev)
      (let ((scheduler (make-instance 'sched:dynamic-scheduler
                                      :vdc-stnu vdc-stnu)))
        (tn:dot-visualize vdc-stnu #p"ma-vdc-stnu-example.ps")
        (sched:print-stnus scheduler)))))

(defun get-schedule-for-simulation ()
  (let* ((vdc-stnu (stnu-for-simulation))
         (clock (exec:make-clock (list :simulated-clock
                                       :sleep-duration 1)))
         (start-timestamp (exec:clock-timestamp clock))
         (dynamic-dispatcher (make-dispatcher clock vdc-stnu :verbose t))
         (observations (make-hash-table :test #'equal))
         (faked-obs-from-defaults (make-hash-table :test #'equal)))

    (setf (gethash 10 observations) "Traverse:0:0")
    (setf (gethash 17 observations) "Confirm:0:0")
    (setf (gethash 30 observations) "Confirm:1:0")

    ;; same logic as the default event observations in kirk-v2/cli
    (flet ((observe-events ()
             (let ((elapsed-time (time:timestamp-difference
                                  (mtk-executive:clock-timestamp clock)
                                  (disp:start-timestamp-of dynamic-dispatcher))))

               (multiple-value-bind (rounded-time remainder) (round elapsed-time)
                 (declare (ignore remainder))

                 (let ((maybe-event-id (gethash rounded-time observations)))
                   (when (and
                          (not (null maybe-event-id))
                          (not (gethash maybe-event-id faked-obs-from-defaults)))

                     (setf (gethash maybe-event-id faked-obs-from-defaults) t)

                     (disp:observe-event! dynamic-dispatcher maybe-event-id))))
               t)))

      (exec:register-tick clock #'observe-events))

    (exec:start-ticking clock)
    (loop :until (disp:done-p dynamic-dispatcher))
    (exec:stop-ticking clock)

    (let ((history (disp::history-of dynamic-dispatcher))
          (result (list '("What" "When (s)"))))
      (alex:maphash-keys #'(lambda (key)
                             (setf result
                                   (append result
                                           (list (list key (round (gethash key history))))))) history)
      ;; TODO wouldn't be a bad idea to sort this in ascending order
      (term:table result :column-width (list 48 9)))))

(defun dynamic-scheduling-observation-runtime ()
  "Runtime of normal scheduling with observatons"
  (let* ((max-i 8)
         (max-j 8)
         (header (list "N" "K" "Samples" "Avg Runtime" "Max Runtime" "Total Runtime" "Std Dev" "Makespan" "I" "J" ))
         (results (list header))
         (results-lock (bt:make-lock))
         (ij-lock (bt:make-lock))
         (ijs-lock (bt:make-lock))
         (ijs (loop :for i :from 1 :upto max-i :append (loop :for j :from 1 :upto max-j :collect (list i j))))
         (completed 0)
         (csv-name (make-pathname
                    ;; :directory '(:relative "data")
                    :name (format nil "observations-~Dx~D-~D.csv" max-i max-j (yyyymmddhhmmss))))
         (is-confirm-re (ppcre:create-scanner "^Confirm:\d:\d$")))

    (append-to-csv-file csv-name header)

    (loop :repeat (length ijs)
          :do
             (bt:make-thread
              (lambda ()
                (let* (i
                       j
                       makespan
                       completed-run-p)

                  (bt:with-lock-held (ij-lock)
                    (let ((ij (pop ijs)))
                      (setf i (first ij))
                      (setf j (second ij))))

                  (loop :until completed-run-p
                        :do (handler-case
                                (multiple-value-bind (vdc-stnu possible-observations) (find-vdc-stnu i j)

                                  (let* ((clock (exec:make-clock (list :simulated-clock
                                                                       :sleep-duration 1)))
                                         (start-timestamp (exec:clock-timestamp clock))
                                         (dynamic-dispatcher (make-dispatcher clock vdc-stnu :verbose nil))
                                         (timer (benchmark:make-timer))
                                         (fdc-stnu (sched:fdc-stnu-of (disp::scheduler-of dynamic-dispatcher)))
                                         (N (hash-table-count (tn::events-by-id fdc-stnu)))
                                         (K (loop :for constraint :being :the hash-value
                                                    :in (tn::constraints-by-id fdc-stnu)
                                                  :when (typep constraint 'tn:simple-contingent-temporal-constraint)
                                                    :count 1))
                                         (already-triggered-obs))
                                    (setf (disp::observe-event-timer-of dynamic-dispatcher) timer)

                                    (format t "BENCH: Found ~Dx~D STNU, N: ~A, K: ~A~%"
                                            i j N K)

                                    ;; buffer contingent events to cause optimistic rescheduling
                                    (flet ((trigger-optimistic-rescheduling ()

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

                                                     (when (= elapsed-time obs-elapsed-time)
                                                       (format t "BENCH ~Ax~A: Attempting observation of ~A at ~A = ~A after ~A~%"
                                                               i j to-event-id obs-elapsed-time time-delta commitment)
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
                                    (exec:stop-ticking clock)

                                    (bt:with-lock-held (results-lock)
                                      (benchmark:do-metrics (metric timer)
                                        (when (equal (type-of metric) 'benchmark:user-run-time)
                                          (let* ((data (list N K
                                                             (benchmark:sample-size metric)
                                                             (format nil "~f" (benchmark:compute :average metric))
                                                             (format nil "~f" (benchmark:compute :maximum metric))
                                                             (format nil "~f" (benchmark:compute :total metric))
                                                             (format nil "~f" (benchmark:compute :deviation metric))
                                                             makespan
                                                             i j))
                                                 (new-row (list data)))

                                            (append-to-csv-file csv-name data)
                                            (setf results (append results new-row))
                                            (incf completed)
                                            (format t "Completed ~Ax~A: ~D/~D~%" i j completed (* max-i max-j))))))))

                              (error (e) (format t "Bench ~Ax~A: Retrying ~A~%" i j e))))))))

    (loop :until (equal completed (* max-i max-j)))
    (print results)
    (format t "~%Wrote output to: ~A~%" csv-name)
    (cl-csv:write-csv results :stream csv-name)))

(defun dynamic-scheduling-scheduling-runtime ()
  "Runtime of normal scheduling with observatons"
  (let* ((max-i 8)
         (max-j 8)
         (header (list "N" "K" "Samples" "Avg Runtime" "Max Runtime" "Total Runtime" "Std Dev" "Makespan" "I" "J" ))
         (results (list header))
         (results-lock (bt:make-lock))
         (ij-lock (bt:make-lock))
         (ijs-lock (bt:make-lock))
         (ijs (loop :for i :from 1 :upto max-i :append (loop :for j :from 1 :upto max-j :collect (list i j))))
         (completed 0)
         (csv-name (make-pathname
                    ;; :directory '(:relative "data")
                    :name (format nil "scheduling-~Dx~D-~D.csv" max-i max-j (yyyymmddhhmmss)))))

    (append-to-csv-file csv-name header)

    (loop :repeat (length ijs)
          :do
             (bt:make-thread
              (lambda ()
                (let* (i
                       j
                       makespan
                       completed-run-p)

                  (bt:with-lock-held (ij-lock)
                    (let ((ij (pop ijs)))
                      (setf i (first ij))
                      (setf j (second ij))))

                  (loop :until completed-run-p
                        :do (handler-case
                                (multiple-value-bind (vdc-stnu possible-observations) (find-vdc-stnu i j)

                                  (let* ((clock (exec:make-clock (list :simulated-clock
                                                                       :sleep-duration 1)))
                                         (start-timestamp (exec:clock-timestamp clock))
                                         (dynamic-dispatcher (make-dispatcher clock vdc-stnu :verbose nil))
                                         (timer (benchmark:make-timer))
                                         (fdc-stnu (sched:fdc-stnu-of (disp::scheduler-of dynamic-dispatcher)))
                                         (N (hash-table-count (tn::events-by-id fdc-stnu)))
                                         (K (loop :for constraint :being :the hash-value
                                                    :in (tn::constraints-by-id fdc-stnu)
                                                  :when (typep constraint 'tn:simple-contingent-temporal-constraint)
                                                    :count 1))
                                         (already-triggered-obs))
                                    (setf (disp::schedule-update-timer-of dynamic-dispatcher) timer)

                                    (format t "BENCH: Found ~Dx~D STNU, N: ~A, K: ~A~%"
                                            i j N K)

                                    (exec:start-ticking clock)
                                    (loop :until (disp:done-p dynamic-dispatcher))
                                    (setf makespan (exec::simulated-clock-time clock))
                                    (setf completed-run-p t)
                                    (exec:stop-ticking clock)

                                    (bt:with-lock-held (results-lock)
                                      (benchmark:do-metrics (metric timer)
                                        (when (equal (type-of metric) 'benchmark:user-run-time)
                                          (let* ((data (list N K
                                                             (benchmark:sample-size metric)
                                                             (format nil "~f" (benchmark:compute :average metric))
                                                             (format nil "~f" (benchmark:compute :maximum metric))
                                                             (format nil "~f" (benchmark:compute :total metric))
                                                             (format nil "~f" (benchmark:compute :deviation metric))
                                                             makespan
                                                             i j))
                                                 (new-row (list data)))

                                            (append-to-csv-file csv-name data)
                                            (setf results (append results new-row))
                                            (incf completed)
                                            (format t "Completed ~Ax~A: ~D/~D~%" i j completed (* max-i max-j))))))))

                              (error (e) (format t "Bench ~Ax~A: Retrying ~A~%" i j e))))))))

    (loop :until (equal completed (* max-i max-j)))
    (print results)
    (format t "~%Wrote output to: ~A~%" csv-name)
    (cl-csv:write-csv results :stream csv-name)))

(defun dynamic-scheduling-tick-runtime ()
  "Runtime of normal scheduling with observatons"
  (let* ((max-i 8)
         (max-j 8)
         (header (list "N" "K" "Samples" "Avg Runtime" "Max Runtime" "Total Runtime" "Std Dev" "Makespan" "I" "J" ))
         (results (list header))
         (results-lock (bt:make-lock))
         (ij-lock (bt:make-lock))
         (ijs-lock (bt:make-lock))
         (ijs (loop :for i :from 1 :upto max-i :append (loop :for j :from 1 :upto max-j :collect (list i j))))
         (completed 0)
         (csv-name (make-pathname
                    ;; :directory '(:relative "data")
                    :name (format nil "tick-~Dx~D-~D.csv" max-i max-j (yyyymmddhhmmss)))))

    (append-to-csv-file csv-name header)

    (loop :repeat (length ijs)
          :do
             (bt:make-thread
              (lambda ()
                (let* (i
                       j
                       makespan
                       completed-run-p)

                  (bt:with-lock-held (ij-lock)
                    (let ((ij (pop ijs)))
                      (setf i (first ij))
                      (setf j (second ij))))

                  (loop :until completed-run-p
                        :do (handler-case
                                (multiple-value-bind (vdc-stnu possible-observations) (find-vdc-stnu i j)

                                  (let* ((clock (exec:make-clock (list :simulated-clock
                                                                       :sleep-duration 1)))
                                         (start-timestamp (exec:clock-timestamp clock))
                                         (dynamic-dispatcher (make-dispatcher clock vdc-stnu :verbose nil))
                                         (timer (benchmark:make-timer))
                                         (fdc-stnu (sched:fdc-stnu-of (disp::scheduler-of dynamic-dispatcher)))
                                         (N (hash-table-count (tn::events-by-id fdc-stnu)))
                                         (K (loop :for constraint :being :the hash-value
                                                    :in (tn::constraints-by-id fdc-stnu)
                                                  :when (typep constraint 'tn:simple-contingent-temporal-constraint)
                                                    :count 1))
                                         (already-triggered-obs))
                                    (setf (disp::tick-timer-of dynamic-dispatcher) timer)

                                    (format t "BENCH: Found ~Dx~D STNU, N: ~A, K: ~A~%"
                                            i j N K)

                                    (exec:start-ticking clock)
                                    (loop :until (disp:done-p dynamic-dispatcher))
                                    (setf makespan (exec::simulated-clock-time clock))
                                    (setf completed-run-p t)
                                    (exec:stop-ticking clock)

                                    (bt:with-lock-held (results-lock)
                                      (benchmark:do-metrics (metric timer)
                                        (when (equal (type-of metric) 'benchmark:user-run-time)
                                          (let* ((data (list N K
                                                             (benchmark:sample-size metric)
                                                             (format nil "~f" (benchmark:compute :average metric))
                                                             (format nil "~f" (benchmark:compute :maximum metric))
                                                             (format nil "~f" (benchmark:compute :total metric))
                                                             (format nil "~f" (benchmark:compute :deviation metric))
                                                             makespan
                                                             i j))
                                                 (new-row (list data)))

                                            (append-to-csv-file csv-name data)
                                            (setf results (append results new-row))
                                            (incf completed)
                                            (format t "Completed ~Ax~A: ~D/~D~%" i j completed (* max-i max-j))))))))

                              (error (e) (format t "Bench ~Ax~A: Retrying ~A~%" i j e))))))))

    (loop :until (equal completed (* max-i max-j)))
    (print results)
    (format t "~%Wrote output to: ~A~%" csv-name)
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
           (let* ((i i)
                  (j j)
                  (timer (benchmark:make-timer))
                  (N (+ 2 (* 6 i j))) ; 4 events per activity + 2 normalized lower bounds + all:start + all:end
                  (K (* 2 i j)) ; 2 ctg events per activity
                  makespan
                  completed-run-p)

             (loop :until completed-run-p
                   :do (handler-case
                           (multiple-value-bind (vdc-stnu possible-observations)
                               (find-vdc-stnu i j :early t)
                             (format t "Found ~Dx~D STNU~%" i j)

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
                                                          to-event-id obs-elapsed-time time-delta commitment i j)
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
           (let* ((i i)
                  (j j)
                  (timer (benchmark:make-timer))
                  (N (+ 2 (* 6 i j))) ; 4 events per activity + 2 normalized lower bounds + all:start + all:end
                  (K (* 2 i j)) ; 2 ctg events per activity
                  makespan
                  completed-run-p)

             (loop :until completed-run-p
                   :do (handler-case
                           (multiple-value-bind (vdc-stnu possible-observations)
                               (find-vdc-stnu i j :early t)
                             (format t "Found ~Dx~D STNU~%" i j)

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
                                                          to-event-id obs-elapsed-time time-delta commitment i j)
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
  ;; (dynamic-scheduling-observation-runtime)
  ;; (dynamic-scheduling-scheduling-runtime)
  (dynamic-scheduling-tick-runtime)
  ;; (dynamic-scheduling-with-early-observations-buffering)
  ;; (dynamic-scheduling-with-early-observations-opt-resched)
  )
