(uiop:define-package #:kirk-v2/cli
  (:use #:cl
        #:cl-json
        #:clingon
        #:kirk-v2
        #:mtk-executive
        #:mtk-executive-hunchentoot)
  (:local-nicknames (#:alex #:alexandria)
                    (#:sched #:kirk-v2/scheduler))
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
   :sub-commands (list (run/command))))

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

(defun run/command ()
  "Run Kirk and immediately dispatch a plan"
  (clingon:make-command
   :name "run"
   :description "Spin up Kirk and immediately start dispatching a plan. You must include a path to an RMPL file. If there is no child executive, the schedule is simply printed. When Kirk executes an event through a driver, it will inform peer Kirks about the event. When Kirk receives an observation, it will tell peers about the event."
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
                           :my-address (clingon:getopt cmd :my-address)
                           :verbosep (clingon:getopt cmd :verbose))))

(defun run/options ()
  "Options for `run'"
  (list
   (clingon:make-option
    :integer
    :long-name "port"
    :short-name #\p
    :description "Port to listen for contingent event observations on. Expects to receive POST messages to / with the POST body set to {'event-id': 'ACTUAL-EVENT-ID'}. If not set, contingent events are manually observed by pressing number keys. When used in conjunction with `-a', you should also use the `-m' option to provide your own address, else you risk infinitely recursing observations."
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
    :description "PROTOCOL://IP:PORT address of an executive that should receive messages when this agent executes a free (and real) event. Use this option multiple times if there are multiple peers. When used in conjunction with `-p', you should also use the `-m' option to provide your own address, else you risk infinitely recursing observations."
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
    :string
    :long-name "my-address"
    :short-name #\m
    :description "protocol://ip:port address of this Kirk instance. Required if you want multiple Kirks to communicate safely."
    :initial-value nil
    :key :my-address)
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

(defun broadcast-event (event-id &key peer-addresses my-address fake-gammabar)
  "Let peer Kirks know about an event that we observed"
  (let* ((receivers (alex:flatten (list peer-addresses my-address))))
    (loop :for peer-address :in peer-addresses
          :do (when (not (null fake-gammabar))
                ;; FIXME this all needs to be removed after Cam's demo
                ;; Do not use if there is more than one peer
                (let ((sleep-time (+ (first fake-gammabar) (random (apply #'- (reverse fake-gammabar))))))
                  ;; sleep a random amount of time in the fake observation delay range before sending
                  (cl-ansi-text:with-color (:red :effect :bright)
                    (format t "Faking delay of ~A for ~A~%" sleep-time event-id))

                  (sleep sleep-time))

                (cl-ansi-text:with-color (:blue :effect :bright)
                  (format t "Sending peer ~A observation of ~A~%" peer-address event-id))

                (handler-case
                    (multiple-value-bind (body status-code headers uri stream must-close reason-phrase)
                        (drakma:http-request peer-address
                                             :method :post
                                             :content-type "application/json"
                                             :content (jsown:to-json
                                                       (jsown:new-js
                                                         ("event-ids" (list event-id))
                                                         ("receivers" receivers)))
                                             :redirect t
                                             :want-stream nil)

                      (declare (ignore body headers uri stream must-close reason-phrase))

                      (when (> status-code 299)
                        (cl-ansi-text:with-color (:yellow :effect :bright)
                          (format t "Received status code ~A sending events ~A to peer ~A (ignored)~%" status-code (list event-id) peer-address))))

                  (error (e)
                    (cl-ansi-text:with-color (:yellow :effect :bright)
                      (format t "Error sending events ~A to peer ~A: ~A (ignored)~%" (list event-id) peer-address e))))))))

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
                                my-address
                                verbosep)
  "One shot `kirk'. Launch Kirk and immediately execute a schedule"
  ;; we're safe to load RMPL because the pre-run hook checked the file's existence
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

           (subprocess-command (&key start-event-id (end-event-id ""))
             ;; use a template string create to the subprocess command to run based on the event being
             ;; dispatched
             (cons "sh" (list "-c" (format nil driver start-event-id end-event-id)))))

      (let* ((child-executive (if (and (not (equal driver "")) (not simulate-p))
                                  (make-instance 'subprocess-executive
                                                 :command #'subprocess-command)
                                  (make-instance 'echo-executive)))
             (kirk (make-instance 'kirk-v2:kirk-executive
                                  :child-executive child-executive
                                  :peer-addresses peer-addresses
                                  :my-address my-address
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

        ;; figure out how we get contingent events monitored. either we spin up a server or we
        ;; listen for keypresses
        (let* ((ctg-event-ids (kirk-v2/executive:list-ctg-events kirk))
               (ctg-server-thread
                 (when should-serve-p
                   (bt:make-thread (lambda ()
                                     (cl-ansi-text:with-color (:blue :effect :bright)
                                       (format t "Listening for event observations on port ~A~%" port))
                                     (easy-routes:defroute receive-observation ("/" :method :post) ()
                                       (let* ((data-string (hunchentoot:raw-post-data :force-text t))
                                              (json-obj (jsown:parse data-string))
                                              (recorded ())
                                              maybe-event-ids
                                              receivers

                                              ;; HACK remove all this mapping. it's just for Cam's demo
                                              (demo-event-mapping (make-hash-table :test #'equal))
                                              revised-event-id)

                                         ;; TODO remove! this is a HACK for Cam's HW demo.
                                         ;; mapping received contingent events to our event
                                         ;; names should be a CLI arg of some kind (at best)
                                         ;; astro
                                         ;; 0: +ROVER-PUSHING::START+
                                         ;; 1: +WAIT-TWO::START+
                                         ;; 2: +HUMAN-FACETIME::START+
                                         ;; 3: +ROVER-DRILLING::START+
                                         ;; 4: +WAIT-ONE::START+
                                         ;; 5: +HUMAN-CLOSEOUT::START+
                                         ;;
                                         ;; rover
                                         ;; 0: +HUMAN-FACETIME::END+
                                         ;; 1: +WAIT-ONE:END+
                                         ;; 2: +ROVER-DRILLING::END+
                                         ;; 3: +HUMAN-SETUP-SCIENCE::END+
                                         ;; 4: +ROVER-PUSHING::END+

                                         ;; events the rover receives
                                         (setf (gethash "+HUMAN-WAIT-ONE::START+" demo-event-mapping) "+HUMAN-SETUP-SCIENCE::END+")
                                         (setf (gethash "+HUMAN-WAIT-TWO::START+" demo-event-mapping) "+HUMAN-FACETIME::END+")

                                         ;; events the astro receives
                                         (setf (gethash "+ROVER-DRILLING::END+" demo-event-mapping) "+HUMAN-FACETIME::START+")
                                         (setf (gethash "+ROVER-PUSHING::END+" demo-event-mapping) "+HUMAN-CLOSEOUT::START+")

                                         ;; JSON should be in the form of {"event-id": "+FOO::START+"}
                                         (jsown:do-json-keys (keyword value)
                                                             json-obj
                                           (when (equal keyword "event-ids")
                                             (setf maybe-event-ids value))
                                           ;; track who sent what and who they sent it to
                                           (when (equal keyword "receivers")
                                             (setf receivers value)))

                                         (when verbosep
                                           (cl-ansi-text:with-color (:blue :effect :bright)
                                             (format t "CLI: received observation ~A (HTTP)~%" maybe-event-ids)))

                                         (loop :for maybe-event-id :in maybe-event-ids
                                               :do (let ((revised-event-id
                                                           (multiple-value-bind (mapped-event-id mapped-event-p)
                                                               (gethash maybe-event-id demo-event-mapping)
                                                             (if mapped-event-p
                                                                 mapped-event-id
                                                                 maybe-event-id))))

                                                     (format t "HACK:---- mapped ~A to ~A~%" maybe-event-id revised-event-id)

                                                     (when (mtk-executive:observe-event! kirk revised-event-id)
                                                       (push maybe-event-id recorded)

                                                       ;; tell other kirks about this event
                                                       (broadcast-event revised-event-id
                                                                        :peer-addresses (set-difference peer-addresses receivers)
                                                                        :my-address my-address
                                                                        :fake-gammabar nil))))

                                         (format nil (jsown:to-json
                                                      (jsown:new-js
                                                        ("recorded" recorded))))))

                                     (hunchentoot:start server)))))

               ;; allow users to press a number to observe a ctg event
               (ctg-keypress-thread
                 (bt:make-thread (lambda ()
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
                                                     (format t "CLI: received observation ~A (keypress)~%" maybe-event-id)))

                                                 (when (mtk-executive:observe-event! kirk maybe-event-id)
                                                   ;; tell other kirks about this observation
                                                   (broadcast-event maybe-event-id
                                                                    :peer-addresses peer-addresses
                                                                    :my-address my-address
                                                                    ;; HACK REMOVE! this is a hack for Cam's demo
                                                                    :fake-gammabar (list 5 14))))))))))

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
