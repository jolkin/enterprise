;;;; These functions run a given probabilistic temporal checker on a
;;;; set of scenarios.

(in-package #:rubato/benchmarks/old)

;;; data file format:
;;;   filename: zipcar-rubato.log
;;;   line format: id, cc bound, num controllable, num uncontrollable,
;;;                  feasiblep, total runtime,
;;;                  percent master runtime, percent subproblem runtime,
;;;                  num-iterations, [master runtime, subproblem runtime]^n

(defun run-scenario (scenario-filepath temporal-checker log-file)
  (let ((run-record (make-instance 'run-record)))
    ;; Load the scenario from file.
    (multiple-value-bind (pstn cc)
        (read-temporal-network-file scenario-filepath)
      (format t "RUNNING ~s on ~s.~%" temporal-checker scenario-filepath)
      (setf (id run-record) (file-namestring scenario-filepath))
      (setf (cc-bound run-record) (nth 0 cc))
      (setf (num-controllable run-record)
            (length (constraints-with-bounded-durations pstn)))
      (setf (num-uncontrollable run-record)
            (length (constraints-with-probabilistic-durations pstn)))
      ;; Make sure the scenario runs to completion.
      (do ((completedp nil completedp)) (completedp)
        (handler-case
            ;; Run the temporal checker on the scenario.
            (multiple-value-bind (cc-satisfied-p stnu)
                (funcall temporal-checker pstn cc :run-record run-record)
              (format t "solution ~s.~%" cc-satisfied-p)
              (setf completedp t))
          (error (e) (format t "Retrying after error ~s.~%" e)
                     (setf (num-iterations run-record) 0)
                     (setf (master-runtimes run-record) (list 0))
                     (setf (subproblem-runtimes run-record) (list 0))))))
    ;; Log the scenario's run record.
    (setf (master-runtimes run-record) (cdr (master-runtimes run-record)))
    (setf (subproblem-runtimes run-record) (cdr (subproblem-runtimes run-record)))
    (unless (eql 0.0 (total-runtime run-record))
      (setf (percent-master-runtime run-record)
            (/ (apply #'+ (master-runtimes run-record))
               (total-runtime run-record)))
      (setf (percent-subproblem-runtime run-record)
            (/ (apply #'+ (subproblem-runtimes run-record))
               (total-runtime run-record))))
    (when (eql 0.0 (total-runtime run-record))
      (setf (percent-master-runtime run-record) 1.0)
      (setf (percent-subproblem-runtime run-record) 0.0))
    (format log-file "~s, " (id run-record))
    (format log-file "~s, " (cc-bound run-record))
    (format log-file "~s, " (num-controllable run-record))
    (format log-file "~s, " (num-uncontrollable run-record))
    (format log-file "~s, " (feasiblep run-record))
    (format log-file "~s, " (total-runtime run-record))
    (format log-file "~s, " (percent-master-runtime run-record))
    (format log-file "~s, " (percent-subproblem-runtime run-record))
    (format log-file "~s, " (num-iterations run-record))
    (dotimes (itr (num-iterations run-record))
      (format log-file "~s, " (nth itr (master-runtimes run-record)))
      (format log-file "~s, " (nth itr (subproblem-runtimes run-record))))
    (format log-file "~%")
    (format t "results logged.~%")))

(defparameter *zipcar-scenarios-directory-path*
              "/path/to/zipcar-benchmarks/tests")
(defparameter *number-of-scenarios* 1800)
(defparameter *ill-formed-scenarios*
              '(791 904 1089 1137 1289 1339 1574 1612 1712))
(defparameter *data-directory-path*
              "/path/to/rubato/benchmarks/old/data")

(defun benchmark-zipcar-scenarios (scenario-list &key (method :rubato))
  (let (scenario-filepath temporal-checker log-file)
    (case method
      (:rubato
       (setf temporal-checker #'rubato))
      (:without-conflict-discovery
       (setf temporal-checker #'without-conflict-discovery))
      (:risk-minimization
       (setf temporal-checker #'risk-minimization))
      (:uniform-risk-allocation
       (setf temporal-checker #'uniform-risk-allocation))
      (otherwise
       (error "~s is not an available method.~%" method)))
    (setf log-file
          (open (concatenate 'string
                             *data-directory-path* "/"
                             "zipcar-" (string-downcase (symbol-name method))
                             ".log")
                :direction :output
                :if-does-not-exist :create
                :if-exists :append))
    (dolist (scenario-number (remove-ill-formed-scenarios scenario-list))
      (setf scenario-filepath
            (concatenate 'string
                         *zipcar-scenarios-directory-path* "/"
                         "Zipcar-" (write-to-string scenario-number)
                         ".PSTP"))
      ;; (format log-file "Running scenario ~s.~%" scenario-number)
      (run-scenario scenario-filepath temporal-checker log-file))
    (close log-file)))

(defun remove-ill-formed-scenarios (scenario-list)
  (dolist (bad-scenario *ill-formed-scenarios*)
    (delete bad-scenario scenario-list))
  scenario-list)

(defun range (start end)
  (loop for i from start below end collect i))

(defun run-zipcar (scenario-number &key (method :rubato))
  (let (scenario-filepath temporal-checker)
    (case method
      (:rubato
       (setf temporal-checker #'rubato))
      (:without-conflict-discovery
       (setf temporal-checker #'without-conflict-discovery))
      (:risk-minimization
       (setf temporal-checker #'risk-minimization))
      (:uniform-risk-allocation
       (setf temporal-checker #'uniform-risk-allocation))
      (otherwise
       (error "~s is not an available method.~%" method)))
    (setf scenario-filepath
          (concatenate 'string
                       *zipcar-scenarios-directory-path* "/"
                       "Zipcar-" (write-to-string scenario-number)
                       ".PSTP"))
    (multiple-value-bind (pstn cc)
        (read-temporal-network-file scenario-filepath)
      (multiple-value-bind (cc-satisfied-p stnu)
          (funcall temporal-checker pstn cc)
        (format t "feasible? ~s.~%" cc-satisfied-p)
        (format t "stnu ~s.~%" stnu)
        (print-stnu-scratch stnu)))))

(defun print-stnu-scratch (stnu)
  (dolist (constraint (temporal-network-constraints stnu))
    (let ((duration (temporal-constraint-duration constraint)))
      (when (not (temporal-duration-controllable? duration))
        (format t "~s~%" constraint)))))
