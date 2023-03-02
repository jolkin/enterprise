(in-package #:rubato/benchmarks)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; CC-PSTN BENCHMARK INPUTS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *test-pstn* nil)
(defvar *test-cc* nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; LUNAR CONSTRUCTION PLAN SUBSTRUCTURES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun get-tn-object-id (name agent task)
  (intern (format nil "~a-~d-~d" (string-upcase name) agent task)))

(defun initialize-plan-duration (num-agents tasks-per-agent time-per-task)
  (declare (ignore num-agents))
  (make-instance 'temporal-event :network *test-pstn* :id 'start)
  (make-instance 'temporal-event :network *test-pstn* :id 'end)
  (make-instance 'simple-temporal-constraint :network *test-pstn*
                 :id 'deadline
                 :from-event 'start :to-event 'end
                 :lower-bound 0
                 :upper-bound (* tasks-per-agent (+ time-per-task (random 10.0)))))

(defun sample-range (low range)
  (flet ((zrandom (x) (if (or (= x 0) (= x 0.0))
                          0
                          (random (float x)))))
    (+ low (zrandom range))))

(defun generate-interval-params (lb-low lb-range ub-delta-low ub-range)
  (let* ((lb (sample-range lb-low lb-range))
         (ub-low (+ lb ub-delta-low))
         (ub (sample-range ub-low ub-range)))
    (list :lower-bound lb :upper-bound ub)))

(defun generate-normal-dist-params (nom-mean nom-stdev)
  (let* ((stdev (sample-range (* 0.9 nom-stdev) (* 0.2 nom-stdev)))
         (mean (sample-range (- nom-mean (* 0.1 stdev )) (* 0.2 stdev))))
    (list :mean mean :variance (square stdev))))

(defun generate-installation-task (agent task)
  (let* ((a (make-instance 'temporal-event :network *test-pstn*
                           :id (get-tn-object-id 'a agent task)))
         (b (make-instance 'temporal-event :network *test-pstn*
                           :id (get-tn-object-id 'b agent task)))
         (c (make-instance 'temporal-event :network *test-pstn*
                           :id (get-tn-object-id 'c agent task)))
         (d (make-instance 'temporal-event :network *test-pstn*
                           :id (get-tn-object-id 'd agent task)))
         (e (make-instance 'temporal-event :network *test-pstn*
                           :id (get-tn-object-id 'e agent task))))
    (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                   :id (get-tn-object-id 'traverse agent task)
                   :from-event a :to-event b
                   :dist-type 'normal
                   :dist-parameters (generate-normal-dist-params 10 2))
    (apply #'make-instance
           'simple-temporal-constraint :network *test-pstn*
           :id (get-tn-object-id 'install agent task)
           :from-event b :to-event c
           (generate-interval-params 0 0 10 5))
    (make-instance 'probabilistic-temporal-constraint :network *test-pstn*
                   :id (get-tn-object-id 'confirm agent task)
                   :from-event c :to-event d
                   :dist-type 'normal
                   :dist-parameters (generate-normal-dist-params 8 2))
    (apply #'make-instance
           'simple-temporal-constraint :network *test-pstn*
           :id (get-tn-object-id 'wrap-up agent task)
           :from-event d :to-event e
           (generate-interval-params 0 5 12 10))))

(defun get-task-start (agent task)
  (from-event (find-temporal-constraint
               *test-pstn* (get-tn-object-id 'traverse agent task))))

(defun get-task-end (agent task)
  (to-event (find-temporal-constraint
             *test-pstn* (get-tn-object-id 'wrap-up agent task))))

(defun link-agent-installations (agent tasks-per-agent)
  (iter
    (initially
      (make-instance 'simple-temporal-constraint :network *test-pstn*
                     :from-event 'start
                     :to-event (get-task-start agent 1)
                     :lower-bound 0 :upper-bound +inf+))
    (for task from 1 below tasks-per-agent)
    (make-instance 'simple-temporal-constraint :network *test-pstn*
                   :from-event (get-task-end agent task)
                   :to-event (get-task-start agent (1+ task))
                   :lower-bound 0 :upper-bound +inf+)
    (finally
      (make-instance 'simple-temporal-constraint :network *test-pstn*
                     :from-event (get-task-end agent tasks-per-agent)
                     :to-event 'end
                     :lower-bound 0 :upper-bound +inf+))))

(defun serialize-confirmations (num-agents tasks-per-agent)
  (unless (= num-agents 1)
    (iter
      (for agent first 1 then next-agent)
      (for task first 1 then next-task)
      (for (next-agent next-task) = (if (= agent num-agents)
                                        (list 1 (1+ task))
                                        (list (1+ agent) task)))
      (until (> next-task tasks-per-agent))
      (for confirm-1 = (find-temporal-constraint
                        *test-pstn* (get-tn-object-id 'confirm
                                                      agent task)))
      (for confirm-2 = (find-temporal-constraint
                        *test-pstn* (get-tn-object-id 'confirm
                                                      next-agent next-task)))
      (make-instance 'simple-temporal-constraint :network *test-pstn*
                     :from-event (to-event confirm-1)
                     :to-event (from-event confirm-2)
                     :lower-bound 0 :upper-bound +inf+))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; LUNAR CONSTRUCTION PLAN
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun make-scenario (num-agents tasks-per-agent risk-bound time-per-task)
  (setf *test-pstn* (make-probabilistic-simple-temporal-network
                     'construction))
  (initialize-plan-duration num-agents tasks-per-agent time-per-task)
  (iter
    (for agent from 1 to num-agents)
    (iter
      (for task from 1 to tasks-per-agent)
      (generate-installation-task agent task))
    (link-agent-installations agent tasks-per-agent))
  (serialize-confirmations num-agents tasks-per-agent)
  ;; (print-temporal-network *test-pstn*)

  (setf *test-cc* (make-instance 'chance-constraint
                                 :requirements *test-pstn*
                                 :max-prob-violation risk-bound)))

(defun get-uniform-ra-bounds (mean stdev single-tail-mass)
  (let* ((normalized-deviation (inverse-cdf single-tail-mass))
         (delta (abs normalized-deviation)))
    (list :lower-bound (- mean (* stdev delta))
          :upper-bound (+ mean (* stdev delta)))))

(defun apply-uniform-risk-allocation (pstn cc)
  (let* ((num-prob-durs (let ((count 0))
                          (do-prob-durs (ptc pstn) (incf count))
                          count))
         (risk-bound (max-prob-violation cc))
         (single-tail-mass (/ risk-bound num-prob-durs 2))
         (stnu (make-simple-temporal-network-with-uncertainty 'construction-stnu)))
    (do-stcs (stc pstn)
      ;; (print stc)
      ;; (format t "~%    ~s ~s" (lower-bound stc) (upper-bound stc))
      (copy-into-network stc stnu))
    (do-prob-durs (ptc pstn)
      (let ((mean (getf (dist-parameters ptc) :mean))
            (stdev (expt (getf (dist-parameters ptc) :variance) 1/2)))
        ;; (print ptc)
        ;; (format t "~%    ~s ~s ~s" single-tail-mass mean stdev)
        (apply #'make-instance
               'simple-contingent-temporal-constraint :network stnu
               :id (id ptc)
               :from-event (id (from-event ptc)) :to-event (id (to-event ptc))
               (get-uniform-ra-bounds mean stdev single-tail-mass))))
    stnu))

(defun run-scenario (num-agents tasks-per-agent risk-bound run-static-rubato-p time-per-task)
  (let (pstn cc stnu
        dr sr dc sc)
    (make-scenario num-agents tasks-per-agent risk-bound time-per-task)
    (setf pstn *test-pstn*)
    (setf cc *test-cc*)
    (setf stnu (apply-uniform-risk-allocation pstn cc))
    ;; (print-temporal-network stnu)

    (format t "~%    DYNAMIC RUBATO")
    (multiple-value-bind (foundp
                          risk-allocation-ht stnu
                          conflict-set
                          infeasible-constraints infeasibility-variables-ht)
         (handler-case (run-dynamic-rubato pstn cc)
           (floating-point-overflow ()
             (format t "~%FLOATING POINT OVERFLOW")
             nil)
           (floating-point-invalid-operation ()
             (format t "~%FLOATING POINT INVALID OPERATION")
             nil)
           (division-by-zero ()
             (format t "~%DIVISION BY ZERO")
             nil)
           (sb-sys:memory-fault-error ()
             (format t "~%MEMORY FAULT ERROR")
             nil))
      (format t "~%    ~a" foundp)
      (setf dr foundp))

    (if (not run-static-rubato-p)
        (setf sr nil)
        (progn
          (format t "~%    STATIC RUBATO")
          (multiple-value-bind (foundp
                                risk-allocation-ht stnu
                                conflict-set
                                infeasible-constraints infeasibility-variables-ht)
               (handler-case (run-static-rubato pstn cc)
                 (floating-point-overflow ()
                   (format t "~%FLOATING POINT OVERFLOW")
                   nil)
                 (floating-point-invalid-operation ()
                   (format t "~%FLOATING POINT INVALID OPERATION")
                   nil)
                 (division-by-zero ()
                   (format t "~%DIVISION BY ZERO")
                   nil)
                 (sb-sys:memory-fault-error ()
                   (format t "~%MEMORY FAULT ERROR")
                   nil))
            (format t "~%    ~a" foundp)
            (setf sr foundp))))

    (format t "~%    DYNAMIC CONTROLLABILITY")
    (multiple-value-bind (controllablep negcycle)
        (dynamically-controllable? stnu)
      (format t "~%    ~a" controllablep)
      (setf dc controllablep))

    (format t "~%    STRONG CONTROLLABILITY")
    (multiple-value-bind (controllablep negcycle)
        (strongly-controllable? stnu)
      (format t "~%    ~a" controllablep)
      (setf sc controllablep))

    (values dr sr dc sc)))

(defun run-scenarios (agents-range tasks-range risk-bounds run-static-rubato-p time-per-task
                      &key (thread 1) (num-trials 100))
  (let ((directory (concatenate 'string
                                "/home/lisp/common-lisp/rubato/benchmarks/data-"
                                (format nil "~3,'0d" num-trials))))
    (iter
      (for risk-bound in risk-bounds)
      (iter
        (with amin = (first agents-range))
        (with amax = (second agents-range))
        (for num-agents from amin to amax)
        (format t "~%========================================")
        (format t "~%  ~a AGENTS" num-agents)
        (iter
          (with tmin = (first tasks-range))
          (with tmax = (second tasks-range))
          (for tasks-per-agent from tmin to tmax)
          ;; (for total-tasks = (* num-agents tasks-per-agent))
          (format t "~%========================================")
          (format t "~%    ~a RISK BOUND" risk-bound)
          (format t "~%    ~a AGENTS" num-agents)
          (format t "~%    ~a TASKS PER AGENT" tasks-per-agent)

          (with-open-file
              (log-file (concatenate 'string
                                     directory "/"
                                     "risk-" (write-to-string risk-bound) "-"
                                     "agents-" (write-to-string num-agents) "-"
                                     "t=" (write-to-string time-per-task) "-"
                                     "thread-" (write-to-string thread)
                                     ".csv")
               :direction :output
               :if-exists :append
               :if-does-not-exist :create)

            (reinitialize-random-state)
            (iter
              (repeat num-trials)
              (for (values dr sr dc sc) =
                   (run-scenario num-agents tasks-per-agent risk-bound run-static-rubato-p time-per-task))
              (count dr into drs)
              (count sr into srs)
              (count dc into dcs)
              (count sc into scs)
              (finally
                (setf drs (/ (float drs) num-trials))
                (setf srs (/ (float srs) num-trials))
                (setf dcs (/ (float dcs) num-trials))
                (setf scs (/ (float scs) num-trials))
                (format log-file "~s, ~s, ~s, ~s, ~s~%"
                        tasks-per-agent drs srs dcs scs))))

          (format t "~%"))))))
