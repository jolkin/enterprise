(in-package #:kirk-v2/cli)

;; Mutex to serialize planning requests, since RMPL loading touches global state.
(defvar *serve-mutex* (bt:make-lock "kirk-serve-mutex"))

(defun plan-state-plan (state-plan-json)
  "Deserialize a JSON state plan, run the Kirk planner on it, and return
   the result as a JSON string.  Returns NIL if no feasible plan is found."
  (let* ((state-plan (odo:deserialize-from-string state-plan-json))
         (clock (mtk-executive:make-clock :simulated-clock))
         (kirk (make-instance 'kirk-v2:kirk-executive
                              :child-executive (make-instance 'echo-executive)
                              :clock clock
                              :simulate-p t))
         (goal (make-instance 'mtk-executive:state-plan-goal :state-plan state-plan))
         (kirk-context (mtk-executive:make-execution-context
                        kirk nil goal nil
                        (lambda (context message) (declare (ignore context message)))))
         (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
         (plans (mtk-executive:simple-executive-planner-next-plans kirk-planner)))
    (format t "Planning complete. Found ~A plan(s).~%" (length plans))
    (when plans
      (odo:serialize-to-string (first plans)))))

(defun plan-rmpl-file (path-to-rmpl package-name)
  "Plan an RMPL file and return a JSON string in {\"goalPlan\": ...} format.
   Returns NIL if no feasible plan is found."
  (rmpl:load-rmpl path-to-rmpl)
  (let* ((rmpl:*environment* (rmpl:make-environment))
         (rmpl-package-name (intern (string-upcase package-name)))
         (clock (mtk-executive:make-clock :simulated-clock))
         (kirk (make-instance 'kirk-v2:kirk-executive
                              :child-executive (make-instance 'echo-executive)
                              :clock clock
                              :simulate-p t))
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
                        kirk kirk-model kirk-goal kirk-init
                        (lambda (context message) (declare (ignore context message)))))
         (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
         (plans (mtk-executive:simple-executive-planner-next-plans kirk-planner)))
         (format t "Planning complete. Found ~A plan(s).~%" (length plans))
    (when plans
      (odo:serialize-to-string (first plans)))))

(defun serve/options ()
  "Options for the `serve' command"
  (list
   (clingon:make-option
    :integer
    :long-name "port"
    :short-name #\p
    :description "Port number to listen on"
    :initial-value 8000
    :key :port)
   (clingon:make-option
    :string
    :long-name "package-name"
    :short-name #\P
    :description "Default RMPL package name to use when planning"
    :initial-value "main"
    :key :package-name)))

(defun serve/handler (cmd)
  "Handler for the `serve' command. Starts an HTTP server that accepts RMPL
   programs and returns state plans as JSON."
  (let ((port (clingon:getopt cmd :port))
        (default-package (clingon:getopt cmd :package-name)))

    (easy-routes:defroute handle-health ("/health" :method :get) ()
      (setf (hunchentoot:content-type*) "application/json")
      (jsown:to-json (jsown:new-js ("status" "ok"))))

    (easy-routes:defroute handle-plan-request ("/plan" :method :post) ()
      (setf (hunchentoot:content-type*) "application/json")
      (let* ((body (hunchentoot:raw-post-data :force-text t))
             (package-name (or (hunchentoot:header-in* "x-package-name")
                               default-package))
             (tmp-path (uiop:with-temporary-file (:stream s :type "rmpl" :keep t
                                                  :prefix "kirk-serve-")
                         (write-string body s)
                         (pathname s))))
        (unwind-protect
             (bt:with-lock-held (*serve-mutex*)
               (let ((backtrace-str nil))
                 (handler-case
                     (handler-bind
                         ((error (lambda (e)
                                   (declare (ignore e))
                                   (setf backtrace-str
                                         (with-output-to-string (s)
                                           (sb-debug:print-backtrace :stream s :count 50))))))
                       (let ((plan-json (plan-rmpl-file tmp-path package-name)))
                         (if plan-json
                             plan-json
                             (progn
                               (setf (hunchentoot:return-code*) 422)
                               (jsown:to-json
                                (jsown:new-js ("error" "No feasible plan found for the given RMPL program")))))))
                   (error (e)
                     (format t "Error during planning: ~A~%" e)
                     (when backtrace-str
                       (format t "Backtrace:~%~A~%" backtrace-str))
                     (setf (hunchentoot:return-code*) 500)
                     (jsown:to-json
                      (jsown:new-js ("error" (format nil "~A" e))))))))
          (ignore-errors (delete-file tmp-path)))))

    (easy-routes:defroute handle-state-plan-request ("/plan-from-state-plan" :method :post) ()
      "Accept a JSON state plan, run the Kirk planner on it, and return the
       resulting scheduled state plan as JSON."
      (setf (hunchentoot:content-type*) "application/json")
      (let ((body (hunchentoot:raw-post-data :force-text t)))
        (bt:with-lock-held (*serve-mutex*)
          (let ((backtrace-str nil))
            (handler-case
                (handler-bind
                    ((error (lambda (e)
                              (declare (ignore e))
                              (setf backtrace-str
                                    (with-output-to-string (s)
                                      (sb-debug:print-backtrace :stream s :count 50))))))
                  (let ((plan-json (plan-state-plan body)))
                    (if plan-json
                        plan-json
                        (progn
                          (setf (hunchentoot:return-code*) 422)
                          (jsown:to-json
                           (jsown:new-js ("error" "No feasible plan found for the given state plan")))))))
              (error (e)
                (format t "Error during state plan planning: ~A~%" e)
                (when backtrace-str
                  (format t "Backtrace:~%~A~%" backtrace-str))
                (setf (hunchentoot:return-code*) 500)
                (jsown:to-json
                 (jsown:new-js ("error" (format nil "~A" e))))))))))

    (let ((server (make-instance 'easy-routes:routes-acceptor :port port)))
      (hunchentoot:start server)
      (format t "Kirk planning server listening on port ~A~%" port)
      (loop (sleep 60)))))

(defun serve/command ()
  "Create the `serve' sub-command for the Kirk CLI."
  (clingon:make-command
   :name "serve"
   :description "Start an HTTP planning server. Accepts RMPL programs via POST /plan and returns state plans as JSON."
   :usage "[options]"
   :options (serve/options)
   :handler #'serve/handler))
