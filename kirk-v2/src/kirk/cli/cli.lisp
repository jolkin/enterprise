(in-package #:kirk-v2/cli)

(defmethod print-hash-table ((object hash-table) stream)
  (format stream "#HASH{~{~{(~a : ~a)~}~^ ~}}"
          (loop for key being the hash-keys of object
                using (hash-value value)
                collect (list key value))))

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
  (let ((verbosep (clingon:getopt cmd :verbose)))
    (when verbosep (print "Verbose mode enabled"))))

(defun kirk/options ()
  "Returns the options for the `kirk' command"
  (list
   (clingon:make-option
    :boolean/true
    :long-name "verbose"
    :short-name #\v
    :description "Show verbose output"
    :initial-value nil
    :env-vars '("KIRK_VERBOSE")
    :persistent t
    :key :verbose)
   (clingon:make-option
    :string
    :long-name "name"
    :short-name #\n
    :description "Give this instance of Kirk a name. Only used in log messages."
    :initial-value "kirk"
    :env-vars '("KIRK_NAME")
    :persistent t
    :key :name)
   (clingon:make-option
    :boolean/true
    :long-name "interactive"
    :short-name #\i
    :description "Allow users to cause events to be observed online through keypresses"
    :initial-value nil
    :env-vars '("KIRK_INTERACTIVE")
    :persistent t
    :key :interactive)))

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
  "Check the validity of the arguments passed to `run', namely that filepaths are valid"
  (let ((args (clingon:command-arguments cmd)))
    (when (not (equal (length args) 1))
      (print "Error: `kirk' doesn't know what to run.")
      (print "You must provide the path to an RMPL file as an argument. For example: `kirk run path/to/file.rmpl'")
      (clingon:exit 1))
    (unless (uiop:file-exists-p (first args))
      (format t "Error: no such RMPL file: '~A'~%" (first args))
      (print "Kirk needs a valid path to an RMPL file to run")
      (clingon:exit 1))
    (when (and
           (not (null (clingon:getopt cmd :observations-file)))
           (not (uiop:file-exists-p (clingon:getopt cmd :observations-file))))
      (format t "Error: no such observations file: '~A'~%" (first args))
      (print "Kirk was run with -O/--observations but the path to the YAML file was not valid")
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
                           :observations (clingon:getopt cmd :observations)
                           :my-address (clingon:getopt cmd :my-address)
                           :verbosep (clingon:getopt cmd :verbose)
                           :name (clingon:getopt cmd :name)
                           :output-file (clingon:getopt cmd :output-file)
                           :interactive-p (clingon:getopt cmd :interactive))))

(defun run/options ()
  "Options for `run'"
  (list
   (clingon:make-option
    :list
    :long-name "peer"
    :short-name #\a
    :description "PROTOCOL://IP:PORT address of an executive that should receive messages when this agent executes a free (and real) event. Use this option multiple times if there are multiple peers. When used in conjunction with `-a', you should also use the `-m' option to provide your own address, else you risk infinitely recursing observations."
    :key :peers)
   (clingon:make-option
    :string
    :long-name "driver-command"
    :short-name #\d
    :description "Command to run as the driver. Use a lisp format string that gets filled in with the event name, eg. echo 'This event was dispatched: ~A'. The '~A' will become the event name in your command when it is run. Will be ignored if `--simulate' is used"
    :initial-value ""
    :key :driver)
   (clingon:make-option
    :boolean/true
    :long-name "json"
    :short-name #\j
    :description "Output the schedule as JSON to STDOUT. Only works for strongly controllable schedules. This option will override `--verbose'."
    :initial-value nil
    :key :as-json)
   (clingon:make-option
    :string
    :long-name "my-address"
    :short-name #\m
    :description "protocol://ip:port address of this Kirk instance. Required if you want multiple Kirks to communicate safely."
    :initial-value nil
    :env-vars '("KIRK_ADDRESS")
    :key :my-address)
   (clingon:make-option
    :filepath
    :long-name "output"
    :short-name #\o
    :description "File to which to output the final schedule"
    :initial-value ""
    :env-vars '("KIRK_OUTPUT")
    :key :output-file)
   (clingon:make-option
    :boolean/true
    :long-name "optimistic"
    :description "Optimistically try to rewrite constraints if contingent events arrive early."
    :initial-value nil
    :env-vars '("KIRK_OPTIMISTIC")
    :key :optimistic)
   (clingon:make-option
    :string
    :long-name "observations"
    :short-name #\O
    :description "Path to a file with contingent event observation times as newline separated `time: event-id' pairs. These times are considered defaults. If a keypress or network request arrives for the same contingent event before the default, it will be used and the default in this file will be ignored."
    :initial-value nil
    :env-vars '("KIRK_OBSERVATIONS")
    :key :observations)
   (clingon:make-option
    :integer
    :long-name "port"
    :short-name #\p
    :description "Port to listen for contingent event observations on. Expects to receive POST messages to / with the POST body set to {'event-id': 'ACTUAL-EVENT-ID'}. If not set, contingent events are manually observed by pressing number keys or received through `-O/--observations'. When used in conjunction with `-a', you should also use the `-m' option to provide your own address, else you risk infinitely recursing observations."
    :initial-value 0
    :env-vars '("KIRK_PORT")
    :key :port)
   (clingon:make-option
    :string
    :long-name "package-name"
    :short-name #\P
    :description "Package name within RMPL script to call."
    :initial-value "main"
    :env-vars '("KIRK_RMPL_PACKAGE_NAME")
    :key :package-name)
   (clingon:make-option
    :boolean/true
    :long-name "simulate"
    :short-name #\s
    :description "Use a simulated clock. If not set, we use a wall (real-time) clock."
    :initial-value nil
    :key :simulate)
   (clingon:make-option
    :string
    :long-name "tolerance"
    :short-name #\t
    :description "Amount of wiggle room, in seconds, for events to arrive around their expected time. For instance, a tolerance of 0.5 means that a free event that should have an assignment of 25 can be assigned anywhere in [24.5, 25.5]. If dispatched events have uncertainty around their execution (eg. due to network requests), you may want higher tolerances. Ignored when running with `--simulate'."
    :initial-value "0.1"
    :env-vars '("KIRK_TOLERANCE")
    :key :tolerance)
   (clingon:make-option
    :boolean/true
    :long-name "timestamp"
    :short-name #\T
    :description "Use datetime timestamps to represent times. Otherwise, we represent times as elapsed time from the start of execution."
    :initial-value nil
    :key :timestamp)
   (clingon:make-option
    :string
    :long-name "pre-schedule"
    :description "Amount of time, in seconds, to dispatch free events early. If there is unavoidable delay in executing a command, you should consider increasing this value. Ignored when running with `--simulate'."
    :initial-value "0.1"
    :env-vars '("KIRK_PRE_SCHEDULE")
    :key :epsilon)))

(defun prompt (message)
  (format t "~A~%" message)
  (prog1
      (ignore-errors (read-line))
    (format t "~%")))

(defun broadcast-event (event-id &key peer-addresses my-address name)
  "Let peer Kirks know about an event that we observed"
  (let* ((receivers (alex:flatten (list peer-addresses my-address))))
    (loop :for peer-address :in peer-addresses
          :do (progn
                (cl-ansi-text:with-color (:blue :effect :bright)
                  (format t "~A CLI: Sending peer ~A observation of ~A~%" name peer-address event-id))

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

(defun broadcast-events (event-ids &key peer-addresses my-address name)
  "Let peer Kirks know about an event that we observed"
  (let* ((receivers (alex:flatten (list peer-addresses my-address))))
    (loop :for peer-address :in peer-addresses
          :do (progn
                (cl-ansi-text:with-color (:blue :effect :bright)
                  (format t "~A CLI: Sending peer ~A observation of ~A~%" name peer-address event-id))

                (handler-case
                    (multiple-value-bind (body status-code headers uri stream must-close reason-phrase)
                        (drakma:http-request peer-address
                                             :method :post
                                             :content-type "application/json"
                                             :content (jsown:to-json
                                                       (jsown:new-js
                                                         ("event-ids" event-ids)
                                                         ("receivers" receivers)))
                                             :redirect t
                                             :want-stream nil)

                      (declare (ignore body headers uri stream must-close reason-phrase))

                      (when (> status-code 299)
                        (cl-ansi-text:with-color (:yellow :effect :bright)
                          (format t "Received status code ~A sending events ~A to peer ~A (ignored)~%" status-code event-ids peer-address))))

                  (error (e)
                    (cl-ansi-text:with-color (:yellow :effect :bright)
                      (format t "Error sending events ~A to peer ~A: ~A (ignored)~%" event-ids peer-address e))))))))

(defun run-kirk (path-to-rmpl &key optimistic-p
                                driver
                                peer-addresses
                                tolerance
                                epsilon
                                package-name
                                as-json
                                simulate-p
                                timestamp-p
                                observations
                                port
                                my-address
                                verbosep
                                name
                                output-file
                                interactive-p)
  "One shot `kirk'. Launch Kirk and immediately execute a schedule"
  ;; we're safe to load RMPL because the pre-run hook checked the file's existence
  (rmpl:load-rmpl path-to-rmpl)

  (let* ((rmpl:*environment* (rmpl:make-environment))
         (rmpl-package-name (intern (string-upcase package-name)))
         (clock (mtk-executive:make-clock (if simulate-p :simulated-clock :wall-clock)))
         ;; default obs are stored as `{time: event-id}'
         (ctg-event-default-obs (if (not (null observations))
                                    (cl-yaml:parse (uiop:read-file-string observations))
                                    (make-hash-table)))
         ;; can't serve if we're simulating
         (should-serve-p (and (not (equal port 0)) (not simulate-p)))
         (server (if should-serve-p
                     (make-instance 'easy-routes:routes-acceptor :port port)
                     nil))
         runningp
         done-p)

    (when (not (rmpl/package:find-package rmpl-package-name))
      (format t "~A Error: no such package: '~A'~%Kirk needs to know the package name of the RMPL you want to run~%" name package-name)
      (clingon:exit 1))

    (when (plusp (hash-table-count ctg-event-default-obs))
      (format t "~A Found default observations file~%" name))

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
                    ;; (event-timestamp (mtk-executive:time-of message))
                    ;; (elapsed-time (mtk-executive:seconds-elapsed
                    ;;                (mtk-executive:start-timestamp-of kirk)
                    ;;                event-timestamp))
                    ;; (event-time (if timestamp-p event-timestamp elapsed-time))
                    )
               ;; (event-time event-timestamp))

               (cl-ansi-text:with-color (:green :effect :bright)
                 (format t "~A Confirmed execution: ~A~%" name event-name))

               ;; this is what actually kills execution and all the threads that are created below
               (when (equal event-name "+End-Execution+")
                 (setf done-p t))))

           (subprocess-command (&key start-event-id (end-event-id ""))
             ;; use a template string create to the subprocess command to run based on the event being
             ;; dispatched
             (cons "sh" (list "-c" (format nil driver start-event-id end-event-id))))

           (output-command (&rest args)
             (when (not (uiop:emptyp name))
               (format t "~A: " name))
             (apply #'format args)))

      (let* ((actual-tolerance (parse-number:parse-number (if simulate-p "0.0" tolerance)))
             (actual-epsilon (parse-number:parse-number (if simulate-p "0.0" epsilon)))
             (child-executive (if (and (not (equal driver "")) (not simulate-p))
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
                                  :tolerance actual-tolerance
                                  :epsilon actual-epsilon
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
             (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner))

             (mailbox (safe-queue:make-mailbox))
             (driver (make-instance 'disp::mtk-executive-event-driver
                                    :simulate-p simulate-p
                                    :child-executive child-executive
                                    :context kirk-context
                                    :plan (first kirk-plan)
                                    :clock clock
                                    :mailbox mailbox))
             (dynamic-dispatcher (make-instance 'disp:dynamic-dispatcher
                                                :driver driver
                                                :clock clock
                                                :mailbox mailbox
                                                :optimistic optimistic-p
                                                :tolerance actual-tolerance
                                                :epsilon actual-epsilon
                                                :plan (first kirk-plan)
                                                :output-command #'output-command
                                                :verbose verbosep))

             (ctg-event-ids (map 'list #'first (remove-if-not #'second
                                                              (disp:all-events dynamic-dispatcher))))

             (printed-time-this-second (make-hash-table :test #'equal))
             (faked-obs-from-defaults (make-hash-table :test #'equal))
             broadcasted-events)

        ;; log times, check for default ctg events
        (flet ((print-time ()
                 (let* ((elapsed-time (time:timestamp-difference
                                       (mtk-executive:clock-timestamp clock)
                                       (disp:start-timestamp-of dynamic-dispatcher))))

                   (multiple-value-bind (rounded-time remainder) (round elapsed-time)

                     ;; only print the time once
                     (unless (not (null (gethash rounded-time printed-time-this-second)))
                       (setf (gethash rounded-time printed-time-this-second) t)

                       (when verbosep
                         (format uiop:*stdout* "~A t=~d~%" name rounded-time))))
                   t))

               ;; if a yaml file of default events was passed to kirk, observe events at the right
               ;; time
               (observe-default-events ()
                 (let* ((elapsed-time (time:timestamp-difference
                                       (mtk-executive:clock-timestamp clock)
                                       (disp:start-timestamp-of dynamic-dispatcher))))

                   (multiple-value-bind (rounded-time remainder) (round elapsed-time)

                     ;; observe any contingent events in the default observations file
                     (let ((maybe-event-id (gethash rounded-time ctg-event-default-obs)))
                       (when (and
                              ;; the user included this event in the default observations file
                              (not (null maybe-event-id))
                              ;; we are within the time to dispatch
                              (<= (abs remainder) actual-epsilon)
                              ;; the event has not been observed
                              (not (gethash maybe-event-id faked-obs-from-defaults)))

                         ;; don't try to observe it a second time
                         (setf (gethash maybe-event-id faked-obs-from-defaults) t)

                         (when verbosep
                           (format uiop:*stdout* "~A CLI: Simulating observation of ~A~%" name maybe-event-id))

                         ;; schedule the event
                         (when (disp:observe-event! dynamic-dispatcher (string-upcase maybe-event-id))
                           (broadcast-event (string-upcase maybe-event-id)
                                            :peer-addresses peer-addresses
                                            :my-address my-address
                                            :name name)))))
                   t))

               ;; check for events that have been scheduled and broadcast them
               (broadcast-events ()
                 (let* ((scheduled-events (alex:hash-table-keys (disp::history-of dynamic-dispatcher)))
                        (events-to-be-broadcasted (set-difference scheduled-events broadcasted-events)))
                   (broadcast-events events-to-be-broadcasted
                                     :peer-addresses peer-addresses
                                     :my-address my-address
                                     :name name)
                   (setf broadcasted-events (append broadcasted-events events-to-be-broadcasted))

                   t))

               ;; listen for events
               (spin-up-server ()
                 (cl-ansi-text:with-color (:blue :effect :bright)
                   (format t "Listening for event observations on port ~A~%" port))
                 (easy-routes:defroute receive-observation ("/" :method :post) ()
                   (let* ((data-string (hunchentoot:raw-post-data :force-text t))
                          (json-obj (jsown:parse data-string))
                          (recorded ())
                          maybe-event-ids
                          receivers

                          revised-event-id)

                     ;; JSON should be in the form of {"event-id": "+FOO::START+"}
                     (jsown:do-json-keys (keyword value) json-obj
                       (when (equal keyword "event-ids")
                         (setf maybe-event-ids value))
                       ;; track who sent what and who they sent it to
                       (when (equal keyword "receivers")
                         (setf receivers value)))

                     (when verbosep
                       (cl-ansi-text:with-color (:blue :effect :bright)
                         (format t "~A CLI: received observation ~A (HTTP)~%" name maybe-event-ids)))

                     (loop :for maybe-event-id :in maybe-event-ids
                           :do (when (disp:observe-event! dynamic-dispatcher maybe-event-id)
                                 (push maybe-event-id recorded)

                                 ;; tell other kirks about this event
                                 (broadcast-event revised-event-id
                                                  :peer-addresses (set-difference peer-addresses receivers)
                                                  :my-address my-address
                                                  :name name)))

                     (format nil (jsown:to-json
                                  (jsown:new-js
                                   ("recorded" recorded))))))

                 (hunchentoot:start server))

               (listen-for-keypresses ()
                 (loop :until done-p
                       :do (let* ((keyboard-event (read-event))
                                  (maybe-number (digit-char-p (keypress-character keyboard-event)))
                                  (maybe-event-id (if (not (null maybe-number))
                                                      (nth maybe-number ctg-event-ids)
                                                      nil))
                                  (event-time (format nil "~d"
                                                      (mtk-executive:seconds-elapsed
                                                       (disp:start-timestamp-of dynamic-dispatcher)
                                                       (mtk-executive:clock-timestamp clock)))))

                             (when (not (null maybe-event-id))
                               (when verbosep
                                 (cl-ansi-text:with-color (:blue :effect :bright)
                                   (format t "CLI: received observation ~A (keypress)~%" maybe-event-id)))

                               (disp:observe-event! dynamic-dispatcher maybe-event-id)
                               ;; (when
                               ;;   ;; tell other kirks about this observation
                               ;;   (broadcast-event maybe-event-id
                               ;;                    :peer-addresses peer-addresses
                               ;;                    :my-address my-address
                               ;;                    :name name))
                               )))))

          ;; prints the time
          (mtk-executive:register-tick clock #'print-time)

          ;; checks for default contingent events to be executed
          (mtk-executive:register-tick clock #'observe-default-events)

          ;; make other kirks aware of what we've scheduled
          ;; (mtk-executive:register-tick clock #'broadcast-events)

          ;; listen for contingent events
          (when should-serve-p
            (bt:make-thread #'spin-up-server))

          ;; allow users to press a number to observe a ctg event
          (when interactive-p
            (bt:make-thread #'listen-for-keypresses))

          ;; let the user know which contingent events are expected to be observed
          (when (and (plusp (length ctg-event-ids)) interactive-p)
            (format t "Contingent Event Keypresses:~%")
            (loop :for e :from 0 :to (- (length ctg-event-ids) 1)
                  :do (format t "  ~d: ~a~%" e (nth e ctg-event-ids))))

          ;; start dispatching
          (mtk-executive:start-ticking clock)
          ;; (setf runningp t)

          (loop :until (disp::done-p dynamic-dispatcher))
          (mtk-executive:stop-ticking clock)
          (setf done-p t)

          (unless (null server)
            (hunchentoot:stop server))

          ;; where did these numbers come from? trial and error trying to make the table look decent
          (let ((history (disp::history-of dynamic-dispatcher))
                (result (list '("What" "When (s)"))))
            (alexandria:maphash-keys #'(lambda (key)
                                         (setf result
                                               (append result
                                                       (list (list key (round (gethash key history))))))) history)
            ;; TODO wouldn't be a bad idea to sort this in ascending order
            (when (not (uiop:emptyp output-file))
              (with-open-file (output output-file
                                      :direction :output
                                      :if-does-not-exist :create
                                      :if-exists :supersede)
                (term:table result :column-width (list 48 9) :stream output)))
            (term:table result :column-width (list 48 9))))))))

(defun @json (next)
  (setf (hunchentoot:content-type*) "application/json")
  (funcall next))
