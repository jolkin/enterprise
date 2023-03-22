(uiop:define-package #:kirk-v2/cli
  (:use #:cl
        #:clingon
        #:kirk-v2
        #:mtk-executive
        #:mtk-executive-hunchentoot)
  ;; (:use-reexport #:kirk-v2/executive)
  (:local-nicknames (#:doc #:40ants-doc))
  (:export #:main))

(in-package #:kirk-v2/cli)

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

;; (defun main ()
;;   (print (uiop:command-line-arguments)))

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
    :key :env)
   (clingon:make-option
    :boolean/true
    :long-name "verbose"
    :short-name #\v
    :description "Show verbose output"
    :initial-value nil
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
  (let ((path-to-rmpl (first (clingon:command-arguments cmd)))
        (package-name (clingon:getopt cmd :package-name))
        (real-time-p (clingon:getopt cmd :real-time))
        (child-url (clingon:getopt cmd :child-url))
        (verbosep (clingon:getopt cmd :verbose)))
    (run-kirk path-to-rmpl package-name child-url real-time-p verbosep)))

(defun run/options ()
  "Options for `run'"
  (list
   (clingon:make-option
    :boolean/true
    :long-name "real-time"
    :short-name #\r
    :description "Use a real-time clock to dispatch. Else, use a simulated clock"
    :initial-value nil
    :key :real-time)
   (clingon:make-option
    :string
    :long-name "child-url"
    :short-name #\c
    :description "URL to a child executive that responds to the Enterprise API"
    :initial-value ""
    :key :child-url)
   (clingon:make-option
    :string
    :long-name "package-name"
    :short-name #\p
    :description "Package name within RMPL script to call"
    :initial-value "main"
    :key :package-name)
   (clingon:make-option
    :boolean/true
    :long-name "json"
    :short-name #\j
    :description "Output the schedule as JSON. Only works for strongly controllable schedules (not implemented)"
    :initial-value nil
    :key :as-json)))

(defun main ()
  "The main entrypoint of our CLI program"
  (let ((app (kirk/command)))
    (clingon:run app)))

(defun serve-kirk (verbosep)
  "Open a communication channel with Kirk"
  (flet ((kirk-callback (context message)
           (progn
             (print "Message received:")
             (if (typep message 'mtk-executive:event-executed-message)
                 (print (mtk-executive:event-name-of message))
                 (print message))
             (print (mtk-executive:time-of message)))))

    (let* ((child-executive (make-instance 'echo-executive))
           (kirk (make-instance 'kirk-v2:kirk-executive
                                :child-executive child-executive
                                :clock (mtk-executive:make-clock :wall-clock)
                                :dynamic-p t
                                :verbose nil))
           (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                     :env rmpl:*environment*
                                     :function-args ()
                                     :function-designator (find-symbol (string :main)
                                                                       (rmpl/package:find-package :morning-lecture))))
           (kirk-model (make-instance 'mtk-executive::rmpl-model
                                      :env rmpl:*environment*
                                      :model (find-symbol (string :test-model)
                                                          (rmpl/package:find-package :morning-lecture))))

           (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                     :env rmpl:*environment*
                                     :initial-state ()))
           (kirk-context (mtk-executive:make-execution-context
                          kirk kirk-model kirk-goal kirk-init #'kirk-callback))
           (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
           (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner))
           (acceptor (make-instance 'mtk-executive-hunchentoot:executive-acceptor
                                    :executive kirk
                                    :prefix "/"
                                    :port 8888)))

      (hunchentoot:start acceptor)

      ;; Opening a REPL to keep the server thread alive...
      ;; see https://stackoverflow.com/a/74378878
      (sb-impl::toplevel-init))))

(defun run-kirk (path-to-rmpl package-name child-url real-time-p verbosep)
  "One shot `kirk'. Launch Kirk and immediately execute a schedule"
  (let ((rmpl:*environment* (rmpl:make-environment))
        (rmpl-package-name (intern (string-upcase package-name))))

    (rmpl:load-rmpl path-to-rmpl)

    ;; TODO we may need to use the callback to kill the run when we receive the execution-completed (name?) event
    (flet ((kirk-callback (context message)
             (progn
               (print "Message received:")
               (if (typep message 'mtk-executive:event-executed-message)
                   (print (mtk-executive:event-name-of message))
                   (print message))
               (print (mtk-executive:time-of message)))))

      (let* ((child-executive (make-instance 'echo-executive))
             (kirk (make-instance 'kirk-v2:kirk-executive
                                  :child-executive child-executive
                                  :clock (mtk-executive:make-clock :wall-clock)
                                  :dynamic-p t
                                  :verbose nil))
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
                            kirk kirk-model kirk-goal kirk-init #'kirk-callback))
             (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
             (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))

        (mtk-executive:execute-plan! kirk-context kirk-plan)

        ;; Opening a REPL to keep the thread alive...
        ;; see https://stackoverflow.com/a/74378878
        (sb-impl::toplevel-init)))))
