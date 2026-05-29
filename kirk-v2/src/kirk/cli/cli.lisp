(uiop:define-package #:kirk-v2/cli
  (:use #:cl
        #:cl-json
        #:clingon
        #:kirk-v2
        #:mtk-executive
        #:mtk-executive-hunchentoot)
  (:import-from :alexandria :if-let)
  (:local-nicknames (#:sched #:kirk-v2/scheduler)
                    (#:dex #:dexador))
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
   :sub-commands (list (run/command) (serve/command))))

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
  "Handle 'serve' commands"
  (let ((port (clingon:getopt cmd :port))
        (peers (clingon:getopt cmd :peers)))
    (format t "Listening on port ~A!~%" port)
    (serve-kirk port (clingon:getopt cmd :verbose) peers))

  )

(defun serve/options ()
  "Options for `serve'"
  (list
   (clingon:make-option
    :integer
    :long-name "port"
    :short-name #\p
    :description "Port number to open"
    :initial-value 8000
    :key :port)
   (clingon:make-option
    :list
    :long-name "peer"
    :short-name #\a
    :description "PROTOCOL://IP:PORT address of an executive that should receive messages when this agent executes a free (and real) event. Use this option multiple times if there are multiple peers."
    :key :peers)))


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
                           :peer-addresses (clingon:getopt cmd :peers)
                           :tolerance (clingon:getopt cmd :tolerance)
                           :epsilon (clingon:getopt cmd :epsilon)
                           :package-name (clingon:getopt cmd :package-name)
                           :simulate-p (clingon:getopt cmd :simulate)
                           :timestamp-p (clingon:getopt cmd :timestamp)
                           :as-json (clingon:getopt cmd :as-json)
                           :port (clingon:getopt cmd :port)
                           :verbosep (clingon:getopt cmd :verbose)
                           :planner-only (clingon:getopt cmd :planner-only)
                           :planning-horizon (clingon:getopt cmd :planning-horizon)
                           :dispatcher-url (clingon:getopt cmd :dispatcher-url)
                           :out-file (clingon:getopt cmd :out-file))))

(defun run/options ()
  "Options for `run'"
  (list
   (clingon:make-option
    :boolean/true
    :long-name "planner-only"
    :short-name #\O
    :description "Only run the Kirk planner, instead of full kirk executive (produces state plan without dispatching"
    :initial-value nil
    :key :planner-only)
   (clingon:make-option
    :integer
    :long-name "planning-horizon"
    :short-name #\e
    :description "Time window of input to plan over at a time"
    :initial-value 100000
    :key :planning-horizon)
   (clingon:make-option
    :string
    :long-name "dispatcher-url"
    :short-name #\u
    :description "URL to send state plans to"
    :initial-value nil
    :key :dispatcher-url)
   (clingon:make-option
    :string
    :long-name "out-file"
    :short-name #\f
    :description "file to write state-plan to"
    :initial-value nil
    :key :out-file)
   (clingon:make-option
    :integer
    :long-name "port"
    :short-name #\p
    :description "Port to listen for contingent event observations on. Expects to receive POST messages to / with the POST body set to {'event-id': 'ACTUAL-EVENT-ID'}. If not set, contingent events are manually observed by pressing number keys."
    :initial-value 0
    :key :port)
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
    :list
    :long-name "peer"
    :short-name #\a
    :description "PROTOCOL://IP:PORT address of an executive that should receive messages when this agent executes a free (and real) event. Use this option multiple times if there are multiple peers."
    :key :peers)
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
    :description "Amount of time, in seconds, to dispatch free events early. If there is unavoidable delay in executing a command, you should consider increasing this value."
    :initial-value "0.1"
    :key :epsilon)
   (clingon:make-option
    :boolean/true
    :long-name "timestamp"
    :short-name #\T
    :description "Use datetime timestamps to represent times. Otherwise, we represent times as elapsed time from the start of execution."
    :initial-value nil
    :key :timestamp)
   (clingon:make-option
    :string
    :long-name "package-name"
    :short-name #\P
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

(defun ht-to-list (ht)
  ;;This function just converts a hashtable to a list of its items
  ;;used to get the arguments out of the initial state hash table
  (if ht
      (loop for key being the hash-keys of ht collect (gethash key ht))
      ()))

(defun init-ht (init-context)
  ;;helper function that extracts the hashtable of initial objects
  ;;from the init-context
  (let* ((init-state (mtk-executive::initial-state-of init-context)))
    (if init-state
         (rmpl/initial-states::initial-state-objects-ht (rmpl:get-initial-state init-state))
        ())
   ))

(defun run-kirk (path-to-rmpl &key optimistic-p
                                driver
                                peer-addresses
                                tolerance
                                epsilon
                                package-name
                                as-json
                                simulate-p
                                timestamp-p
                                port
                                verbosep
                                planner-only
                                planning-horizon
                                dispatcher-url
                                out-file
                                )
  "One shot `kirk'. Launch Kirk and immediately execute a schedule"
  ;; we're safe to load RMPL because the pre-run hook checked the file's existence
  (when planner-only
    (run-kirk-planner path-to-rmpl
                      :package-name package-name
                      :planning-horizon planning-horizon
                      :dispatcher-url dispatcher-url
                      :out-file out-file)
    (return-from run-kirk))
  (rmpl:load-rmpl path-to-rmpl)

  (let* ((rmpl:*environment* (rmpl:make-environment))
         (rmpl-package-name (intern (string-upcase package-name)))
         (clock (mtk-executive:make-clock (if simulate-p :simulated-clock :wall-clock)))
         (start-timestamp (mtk-executive:clock-timestamp clock))
         ;; (should-output-p (not as-json))
         (progress 0)
         ;; can't serve if we're simulating
         (should-serve-p (and (not (equal port 0)) (not simulate-p)))
         (server (if should-serve-p
                     (make-instance 'easy-routes:routes-acceptor :port port)
                     nil))
         donep)

    (when (not (rmpl/package:find-package rmpl-package-name))
      (format t "Error: no such package: '~A'~%Kirk needs to know the package name of the RMPL you want to run~%" package-name)
      (clingon:exit 1))

    (flet ((context-callback (context message)
             ;; logging events that are dispatched. not all child executives are guaranteed to send
             ;; event-executed-message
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


               (cl-ansi-text:with-color (:green :effect :bright)
                 (format t "Confirmed execution: ~A at t=~A~%" event-name event-time))

               ;; this is what actually kills execution and all the threads that are created below
               (when (equal event-name "+End-Execution+")
                 (setf donep t))))

           ;;(subprocess-command (&key start-event-id (end-event-id ""))
             ;; use a template string create to the subprocess command to run based on the event being
             ;; dispatched
           ;;  (cons "sh" (list "-c" (format nil driver start-event-id end-event-id))))
           )

      (let* ((child-executive (if (and (not (equal driver "")) (not simulate-p))
                                  (make-instance 'subprocess-executive
                                                 :command #'subprocess-command)
                                  (make-instance 'echo-executive)))
             (kirk (make-instance 'kirk-v2:kirk-executive
                                  :child-executive child-executive
                                  :peer-addresses peer-addresses
                                  :clock clock
                                  :optimistic optimistic-p
                                  :dynamic-p t
                                  :simulate-p simulate-p
                                  :tolerance (parse-number:parse-number tolerance)
                                  :epsilon (parse-number:parse-number epsilon)
                                  :verbose verbosep))
             (kirk-model (make-instance 'mtk-executive::rmpl-model
                                        :env rmpl:*environment*
                                        :model (find-symbol (string :test-model)
                                                            (rmpl/package:find-package rmpl-package-name))))

             (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                       :env rmpl:*environment*
                                       :initial-state (find-symbol (string :start-state)
                                                            (rmpl/package:find-package rmpl-package-name))))
             (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                       :env rmpl:*environment*
                                       :function-args (ht-to-list (init-ht kirk-init))
                                       :function-designator (find-symbol (string :main)
                                                                         (rmpl/package:find-package rmpl-package-name))))

             (kirk-context (mtk-executive:make-execution-context
                            kirk kirk-model kirk-goal kirk-init #'context-callback))
             (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
             (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))
        ;;(break "about to execute")
        (mtk-executive:execute-plan! kirk-context kirk-plan)

        ;; HACK we need to query the dispatcher to get pending ctg events. it takes a couple cycles
        ;; for the executive to create the dispatcher get ready to schedule on another thread
        (sleep 1)

        ;; figure out how we get contingent events monitored. either we spin up a server or we
        ;; listen for keypresses
        (let* ((ctg-event-ids (kirk-v2/executive:list-ctg-events kirk))
               (ctg-monitoring-thread
                 (bt:make-thread (lambda ()
                                   (if should-serve-p
                                       ;; spin up the server
                                       (progn
                                         (easy-routes:defroute receive-observation ("/" :method :post) ()
                                           (let* ((data-string (hunchentoot:raw-post-data :force-text t))
                                                  (json-obj (jsown:parse data-string))
                                                  (recorded ())
                                                  maybe-event-ids)

                                             ;; JSON should be in the form of {"event-id": "+FOO::START+"}
                                             (jsown:do-json-keys (keyword value)
                                               json-obj
                                               (when (equal keyword "event-ids")
                                                 (setf maybe-event-ids value)))

                                             (when verbosep
                                               (cl-ansi-text:with-color (:blue :effect :bright)
                                                 (format t "CLI: received observation ~A~%" maybe-event-ids)))

                                             (loop :for maybe-event-id :in maybe-event-ids
                                                   :do (when (mtk-executive:observe-event! kirk maybe-event-id)
                                                         (push maybe-event-id recorded)))

                                             (format nil (jsown:to-json
                                                          (jsown:new-js
                                                           ("recorded" recorded))))))

                                         (hunchentoot:start server))

                                       ;; allow users to press a number to observe a ctg event
                                       (loop :while (not donep)
                                             :do (let* ((keyboard-event (read-event))
                                                        (maybe-number (digit-char-p (keypress-character keyboard-event)))
                                                        (maybe-event-id (if (not (null maybe-number))
                                                                            (nth maybe-number ctg-event-ids)
                                                                            nil))
                                                        (event-time (format nil "~d"
                                                                            (mtk-executive:seconds-elapsed start-timestamp (mtk-executive:clock-timestamp clock)))))
                                                   (when (not (null maybe-event-id))
                                                     (when verbosep
                                                       (cl-ansi-text:with-color (:blue :effect :bright)
                                                         (format t "CLI: received observation ~A~%" maybe-event-id)))
                                                     (mtk-executive:observe-event! kirk maybe-event-id)))))))))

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

        (unless (null server)
          (hunchentoot:stop server))

        ;; where did these numbers come from? trial and error trying to make the table look decent
        (term:table (kirk-v2/executive::history-list-of kirk) :column-width (list 48 9))))))

(defun @json (next)
  (setf (hunchentoot:content-type*) "application/json")
  (funcall next))

(defun serve-kirk (port verbosep peers)
  "Open a communication channel with Kirk"
  ;;(declare (ignore verbosep))

   (flet ((kirk-callback (context message)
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


               (cl-ansi-text:with-color (:green :effect :bright)
                 (format t "Confirmed execution: ~A at t=~A~%" event-name event-time))

               ;; this is what actually kills execution and all the threads that are created below
               ))
          )

           ;;(subprocess-command (&key start-event-id (end-event-id ""))
             ;; use a template string create to the subprocess command to run based on the event being
             ;; dispatched
           ;;  (cons "sh" (list "-c" (format nil driver start-event-id end-event-id))))


     (let* ((child-executive (make-instance 'echo-executive))
            (should-serve-p t)
            (kirk (make-instance 'kirk-v2:kirk-executive
                                 :child-executive child-executive
                                 :peer-addresses peers
                                 :clock (mtk-executive:make-clock :wall-clock)
                                 :simulate-p nil
                                 :optimistic nil
                                 :dynamic-p t
                                 :tolerance 0.1
                                 :verbose verbosep))
            (server (if should-serve-p
                     (make-instance 'easy-routes:routes-acceptor :port (+ port 1))
                     nil))
            (acceptor (make-instance 'mtk-executive-hunchentoot:executive-acceptor
                                     :executive kirk
                                     :prefix "/"
                                     :port port)))



       (let* (;;(ctg-event-ids (kirk-v2/executive:list-ctg-events kirk))
               (ctg-monitoring-thread
                 (bt:make-thread (lambda ()
                                   (if should-serve-p
                                       ;; spin up the server
                                       (progn
                                         (easy-routes:defroute receive-observation ("/" :method :post) ()
                                           (let* ((data-string (hunchentoot:raw-post-data :force-text t))
                                                  (json-obj (jsown:parse data-string))
                                                  (recorded ())
                                                  maybe-event-ids)

                                             ;; JSON should be in the form of {"event-id": "+FOO::START+"}
                                             (jsown:do-json-keys (keyword value)
                                               json-obj
                                               (when (equal keyword "event-ids")
                                                 (setf maybe-event-ids value)))

                                             (when (not verbosep)
                                               (cl-ansi-text:with-color (:blue :effect :bright)
                                                 (format t "CLI: received observation ~A~%" maybe-event-ids))
                                               (finish-output))

                                             (loop :for maybe-event-id :in maybe-event-ids
                                                   :do (when (mtk-executive:observe-event! kirk maybe-event-id)
                                                         (push maybe-event-id recorded)))

                                             (format nil (jsown:to-json
                                                          (jsown:new-js
                                                           ("recorded" recorded))))))

                                         (hunchentoot:start server))

                                       ;; allow users to press a number to observe a ctg event
                                       (loop :while (not donep)
                                             :do (let* ((keyboard-event (read-event))
                                                        (maybe-number (digit-char-p (keypress-character keyboard-event)))
                                                        (maybe-event-id (if (not (null maybe-number))
                                                                            (nth maybe-number ctg-event-ids)
                                                                            nil))
                                                        (event-time (format nil "~d"
                                                                            (mtk-executive:seconds-elapsed start-timestamp (mtk-executive:clock-timestamp clock)))))
                                                   (when (not (null maybe-event-id))
                                                     (when verbosep
                                                       (cl-ansi-text:with-color (:blue :effect :bright)
                                                         (format t "CLI: received observation ~A~%" maybe-event-id)))
                                                     (mtk-executive:observe-event! kirk maybe-event-id)))))))))

          ;; let the user know which contingent events are expected to be observed
         ;; (when (plusp (length ctg-event-ids))
         ;;   (format t "Contingent Events:~%")
         ;;   (loop :for e :from 0 :to (- (length ctg-event-ids) 1)
         ;;         :do (format t "  ~d: ~a~%" e (nth e ctg-event-ids))))
         )

       ;; keep track of the time and keep the main thread alive while we schedule on one thread and
       ;; prompt for ctg events on another


       ;;     ;; Opening a REPL to keep the server thread alive...
       ;;     ;; see https://stackoverflow.com/a/74378878
       (hunchentoot:start acceptor)
       (sb-impl::toplevel-init))))
;;)))
