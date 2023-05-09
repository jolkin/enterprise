(uiop:define-package #:kirk-v2/cli
  (:use #:cl
        #:cl-json
        #:clingon
        #:kirk-v2
        #:mtk-executive
        #:mtk-executive-hunchentoot)
  (:import-from :alexandria :if-let)
  (:local-nicknames (#:sched #:kirk-v2/scheduler))
  (:export #:main))

(in-package #:kirk-v2/cli)


(defun main ()
  "The main entrypoint for the `kirk' CLI"
  (let ((app (kirk/command)))
    (clingon:run app)))

(defun kirk/command ()
  "Run Kirk"
  (clingon:make-command
   :name "kirk"
   :description "High-level, receding horizon task and motion planner. Named after Captain James T. Kirk of the USS Enterprise (NCC-1701)!"
   :version "0.2.0"
   :authors '("MERS <mers-grads@mit.edu>")
   :license "BSD 2-Clause"
   :options (kirk/options)
   :handler #'kirk/handler
   :sub-commands (list (serve/command)
                       (run/command))))

(defun kirk/handler (cmd)
  "Handler for the `kirk' command"
  (let ((verbosep (clingon:getopt cmd :verbose))
        (env-path (clingon:getopt cmd :env)))
    (when verbosep (print "Verbose mode enabled"))
    (format t "Loading env from ~A!~%" env-path)))

(defun kirk/options ()
  "Returns the options for the `kirk' command"
  (list
   (clingon:make-option
    :string
    :long-name "env"
    :short-name #\e
    :description "Path to .env file"
    :initial-value "./.env"
    :persistent t
    :key :env)
   (clingon:make-option
    :boolean/true
    :long-name "verbose"
    :short-name #\v
    :description "Show verbose output"
    :initial-value nil
    :persistent t
    :key :verbose)))

(defun serve/command ()
  "Open a port and respond to the Enterprise API"
  (clingon:make-command
   :name "serve"
   :description "Open a port and respond to HTTP requests following the Enterprise API"
   :usage "[options]"
   :options (serve/options)
   :handler #'serve/handler))

(defun serve/handler (cmd)
  "Handle `serve' commands"
  (let ((port (clingon:getopt cmd :port)))
    (format t "Listening on port ~A!~%" port)))

(defun serve/options ()
  "Options for `serve'"
  (list
   (clingon:make-option
    :integer
    :long-name "port"
    :short-name #\p
    :description "Port number to open"
    :initial-value 8000
    :key :port)))

(defun run/command ()
  "Run Kirk and immediately dispatch a plan"
  (clingon:make-command
   :name "run"
   :description "Spin up Kirk and immediately start dispatching a plan. You must include a path to an RMPL file. If there is no child executive, the schedule is simply printed"
   :usage "[options] [path/to/plan.rmpl]"
   :options (run/options)
   :pre-hook #'run/pre-hook
   :handler #'run/handler))

(defun run/pre-hook (cmd)
  "Check than `run' received 1 argument and it's a valid filepath"
  (let ((args (clingon:command-arguments cmd)))
    (when (not (equal (length args) 1))
      (print "Error: `kirk' doesn't know what to run.")
      (print "You must provide the path to an RMPL file as an argument. For example: `kirk run path/to/file.rmpl'")
      (clingon:exit 1))
    (unless (uiop:file-exists-p (first args))
      (format t "Error: no such file: '~A'~%" (first args))
      (print "Kirk needs a valid path to an RMPL file to run")
      (clingon:exit 1))))

(defun run/handler (cmd)
  "Handle `run' commands"
  (let ((path-to-rmpl (first (clingon:command-arguments cmd))))
    (run-kirk path-to-rmpl :optimistic-p (clingon:getopt cmd :optimistic)
                           :driver (clingon:getopt cmd :driver)
                           :tolerance (clingon:getopt cmd :tolerance)
                           :epsilon (clingon:getopt cmd :epsilon)
                           :package-name (clingon:getopt cmd :package-name)
                           :child-url (clingon:getopt cmd :child-url)
                           :simulate-p (clingon:getopt cmd :simulate)
                           :timestamp-p (clingon:getopt cmd :timestamp)
                           :as-json (clingon:getopt cmd :as-json)
                           :verbosep (clingon:getopt cmd :verbose))))

(defun run/options ()
  "Options for `run'"
  (list
   (clingon:make-option
    :boolean/true
    :long-name "simulate"
    :short-name #\s
    :description "Use a simulated clock. If not set, we use a wall (real-time) clock."
    :initial-value nil
    :key :simulate)
   (clingon:make-option
    :boolean/true
    :long-name "optimistic"
    :short-name #\o
    :description "Optimistically try to rewrite constraints if contingent events arrive early."
    :initial-value nil
    :key :optimistic)
   (clingon:make-option
    :string
    :long-name "driver-command"
    :short-name #\d
    :description "Command to run as the driver. Use a lisp format string that gets filled in with the event name, eg. echo 'This event was dispatched: ~A'. The '~A' will become the event name in your command when it is run."
    :initial-value ""
    :key :driver)
   (clingon:make-option
    :string
    :long-name "tolerance"
    :short-name #\t
    :description "Amount of wiggle room, in seconds, for events to arrive around their expected time. For instance, a tolerance of 0.5 means that a free event that should have an assignment of 25 can be assigned anywhere in [24.5, 25.5]. If dispatched events have uncertainty around their execution (eg. due to network requests), you may want higher tolerances."
    :initial-value "0.1"
    :key :tolerance)
   (clingon:make-option
    :string
    :long-name "pre-schedule"
    :short-name #\P
    :description "Amount of time, in seconds, to dispatch free events early. If there is unavoidable delay in executing a command, you should consider increasing this value."
    :initial-value "0.1"
    :key :epsilon)
   (clingon:make-option
    :boolean/true
    :long-name "timestamp"
    :short-name #\T
    :description "Use datetime timestamps to represent times. Otherwise, represent times as elapsed time from the start of execution."
    :initial-value nil
    :key :timestamp)
   (clingon:make-option
    :string
    :long-name "child-url"
    :short-name #\c
    :description "URL to a child executive that responds to the Enterprise API."
    :initial-value ""
    :key :child-url)
   (clingon:make-option
    :string
    :long-name "package-name"
    :short-name #\p
    :description "Package name within RMPL script to call."
    :initial-value "main"
    :key :package-name)
   (clingon:make-option
    :boolean/true
    :long-name "json"
    :short-name #\j
    :description "Output the schedule as JSON to STDOUT. Only works for strongly controllable schedules. This option will override --verbose."
    :initial-value nil
    :key :as-json)))

(defun prompt (message)
  (format t "~A~%" message)
  (prog1
      (ignore-errors (read-line))
    (format t "~%")))

(defun run-kirk (path-to-rmpl &key optimistic-p driver tolerance epsilon package-name child-url as-json simulate-p timestamp-p verbosep)
  "One shot `kirk'. Launch Kirk and immediately execute a schedule"

  (declare (ignore child-url))
  ;; we're safe to call this because the pre-run hook checked its existence
  (rmpl:load-rmpl path-to-rmpl)

  (let* ((rmpl:*environment* (rmpl:make-environment))
         (rmpl-package-name (intern (string-upcase package-name)))
         (clock (mtk-executive:make-clock (if simulate-p :simulated-clock :wall-clock)))
         (start-timestamp (mtk-executive:clock-timestamp clock))
         ;; (should-output-p (not as-json))
         (progress 0)
         (schedule (list '("What" "When (s)")))
         donep)

    (when (not (rmpl/package:find-package rmpl-package-name))
      (format t "Error: no such package: '~A'~%Kirk needs to know the package name of the RMPL you want to run~%" package-name)
      (clingon:exit 1))

    ;; TODO we may need to use the callback to kill the run when we receive the execution-completed (name?) event
    (flet ((context-callback (context message)
             (declare (ignore context))
             (let* ((event-name (cond ((typep message 'mtk-executive:execution-started-message)
                                       "+Start-Execution+")
                                      ((typep message 'mtk-executive:event-executed-message)
                                       (mtk-executive:event-name-of message))
                                      ((typep message 'mtk-executive:execution-finished-message)
                                       "+End-Execution+")))
                    (event-timestamp (mtk-executive:time-of message))
                    (elapsed-time (mtk-executive:seconds-elapsed start-timestamp event-timestamp))
                    (event-time (if timestamp-p event-timestamp elapsed-time)))
               (setf schedule (append schedule (list (list event-name (format nil "~d" event-time)))))
               (when verbosep
                 (format t "CLI: Executed ~A at t=~A~%" event-name event-time))
               (when (equal event-name "+End-Execution+")
                 (setf donep t))))
           (subprocess-command (&key event-id)
             (cons "sh" (list "-c" (format nil driver event-id)))))

      (let* ((child-executive (if (not (equal driver ""))
                                  (make-instance 'subprocess-executive
                                                 :command #'subprocess-command)
                                  (make-instance 'echo-executive)))
             (kirk (make-instance 'kirk-v2:kirk-executive
                                  :child-executive child-executive
                                  :clock clock
                                  :optimistic optimistic-p
                                  :dynamic-p t
                                  :simulate-p simulate-p
                                  :tolerance (parse-number:parse-number tolerance)
                                  :epsilon (parse-number:parse-number epsilon)
                                  :verbose verbosep))
             (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                       :env rmpl:*environment*
                                       :function-args ()
                                       :function-designator (find-symbol (string :main)
                                                                         (rmpl/package:find-package rmpl-package-name))))
             (kirk-model (make-instance 'mtk-executive::rmpl-model
                                        :env rmpl:*environment*
                                        :model (find-symbol (string :test-model)
                                                            (rmpl/package:find-package rmpl-package-name))))
             (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                       :env rmpl:*environment*
                                       :initial-state ()))
             (kirk-context (mtk-executive:make-execution-context
                            kirk kirk-model kirk-goal kirk-init #'context-callback))
             (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
             (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))

        (mtk-executive:execute-plan! kirk-context kirk-plan)

        ;; HACK we need to query the dispatcher to get pending ctg events. it takes a couple cycles
        ;; for the executive to create the dispatcher get ready to schedule on another thread
        (sleep 1)

        (let* ((ctg-event-ids (kirk-v2/executive:list-ctg-events kirk))
               (monitoring-thread
                 (bt:make-thread (lambda ()
                                   (progn
                                     (loop :while (not donep)
                                           :do (let* ((keyboard-event (read-event))
                                                      (maybe-number (digit-char-p (keypress-character keyboard-event)))
                                                      (maybe-event (if (not (null maybe-number))
                                                                       (nth maybe-number ctg-event-ids)
                                                                       nil))
                                                      (event-time (format nil "~d"
                                                                          (mtk-executive:seconds-elapsed start-timestamp (mtk-executive:clock-timestamp clock)))))
                                                 (when (not (null maybe-event))
                                                   ;; (format t "Observing: ~S~%" (nth maybe-number ctg-event-ids))
                                                   ;; TODO can we run this in the same thread as the dispatcher? there could be a race condition. what if we update the schedule and invalidate the rted while it's in the middle of a `tick'?
                                                   (mtk-executive:observe-event! kirk maybe-event)
                                                   (setf schedule (append schedule (list (list maybe-event event-time))))))))))))

          ;; let the user know which contingent events are expected to be observed
          (when (plusp (length ctg-event-ids))
            (format t "Contingent Events:~%")
            (loop :for e :from 0 :to (- (length ctg-event-ids) 1)
                  :do (format t "  ~d: ~a~%" e (nth e ctg-event-ids)))))

        ;; keep track of the time and keep the main thread alive while we schedule on one thread and
        ;; prompt for ctg events on another
        (loop :while (not donep)
              :do (progn
                    (when verbosep
                      (format t "t=~d~%"
                              (mtk-executive:seconds-elapsed start-timestamp (mtk-executive:clock-timestamp clock))))
                    (sleep 1)))

        (term:table schedule :column-width (list 48 9))))))

(defun serve-kirk (verbosep)
  "Open a communication channel with Kirk"
  (declare (ignore verbosep))
  ;; (flet ((kirk-callback (context message)
  ;;          (progn
  ;;            (print "Message received:")
  ;;            (if (typep message 'mtk-executive:event-executed-message)
  ;;                (print (mtk-executive:event-name-of message))
  ;;                (print message))
  ;;            (print (mtk-executive:time-of message)))))

  ;;   (let* ((child-executive (make-instance 'echo-executive))
  ;;          (kirk (make-instance 'kirk-v2:kirk-executive
  ;;                               :child-executive child-executive
  ;;                               :clock (mtk-executive:make-clock :wall-clock)
  ;;                               :dynamic-p t
  ;;                               :verbose nil))
  ;;          (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
  ;;                                    :env rmpl:*environment*
  ;;                                    :function-args ()
  ;;                                    :function-designator (find-symbol (string :main)
  ;;                                                                      (rmpl/package:find-package :morning-lecture))))
  ;;          (kirk-model (make-instance 'mtk-executive::rmpl-model
  ;;                                     :env rmpl:*environment*
  ;;                                     :model (find-symbol (string :test-model)
  ;;                                                         (rmpl/package:find-package :morning-lecture))))

  ;;          (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
  ;;                                    :env rmpl:*environment*
  ;;                                    :initial-state ()))
  ;;          (kirk-context (mtk-executive:make-execution-context
  ;;                         kirk kirk-model kirk-goal kirk-init #'kirk-callback))
  ;;          (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
  ;;          (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner))
  ;;          (acceptor (make-instance 'mtk-executive-hunchentoot:executive-acceptor
  ;;                                   :executive kirk
  ;;                                   :prefix "/"
  ;;                                   :port 8888)))

  ;;     (hunchentoot:start acceptor)

  ;;     ;; Opening a REPL to keep the server thread alive...
  ;;     ;; see https://stackoverflow.com/a/74378878
  ;;     (sb-impl::toplevel-init)))
  )

;; (defclass my-model-executive (mtk-executive:echo-executive)
;;   ((events
;;     :initform (safe-queue:make-queue))))

;; (defclass my-model-dispatcher ()
;;   ((executive
;;     :initarg :executive)
;;    (context
;;     :initarg :context
;;     :reader context-of)))

;; (defmethod mtk-executive:simple-executive-make-dispatcher ((executive my-model-executive) context)
;;   (make-instance 'my-model-dispatcher
;;                  :executive executive
;;                  :context context))
