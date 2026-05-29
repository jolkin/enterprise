(in-package #:kirk-v2/cli)

(defun send-plan (context plan endpoint)
  (destructuring-bind (goal exo-plan model) context
    ;;(print "endpoint:")
    ;;(print endpoint)
    ;;(break "executing")
    (let* ((goal-string (if (stringp plan) plan (odo:serialize-list-to-string plan)))
           (goal-backquoted (cl-ppcre:regex-replace-all "\"" goal-string "\\\""))
           (exo-backquoted (cl-ppcre:regex-replace-all "\"" exo-plan "\\\""))
           (content-data (format nil "{\"goalPlan\": \"~a\", \"exoPlan\": \"~a\", \"model\": \"~a\"}"
                                 goal-backquoted exo-backquoted model))
           (response (dexador:request endpoint
                                  :method :post
                                  :headers '(("Content-Type" . "application/json"))
                                  :content content-data
                                  :connect-timeout 300
                                  :read-timeout 300
                                  :keep-alive nil))
                                  ;;:connect-timeout 30
                                  ;;:read-timeout 30))
           )
      response)))

(defun ht-to-list (ht)
  (loop for key being the hash-keys of ht collect (gethash key ht)))


(defun run-kirk-planner (path-to-rmpl &key
                                        package-name
                                        planning-horizon
                                        dispatcher-url
                                        out-file)

  (rmpl:load-rmpl path-to-rmpl)

  (let* (
         (rmpl:*environment* (rmpl:make-environment))
         (rmpl-package-name (intern (string-upcase package-name)))
         (child-executive (make-instance 'mtk-executive:echo-executive))
         ;;(child-executive (make-instance 'subprocess-executive :command #'log-event-execution))
         ;;(p (print (rmpl/package:find-package :glider)))
         (kirk (make-instance 'kirk-v2:kirk-executive
                                :child-executive child-executive
                                :tolerance 5
                                :dynamic-p t
                                :verbose t
                                :simulate-p t))

           (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                     :env rmpl:*environment*
                                     :initial-state (find-symbol (string :start-state)
                                                                 (rmpl/package:find-package rmpl-package-name))))


           (init-ht (rmpl/initial-states::initial-state-objects-ht
                     (rmpl:get-initial-state (mtk-executive::initial-state-of kirk-init))))
           ;;(empty-print (print init-ht))
           ;;(empty (break "pre-glider"))
           ;;(glider-1 (gethash 'glider-1 init-ht));;'simple-auv-magellan::glider init-ht))
           ;;(glider-2 (gethash 'glider-2 init-ht))
           (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                     :env rmpl:*environment*
                                     :function-args (ht-to-list init-ht)
                                     :function-designator (find-symbol (string :main)
                                                                       (rmpl/package:find-package rmpl-package-name))))
           (kirk-model (make-instance 'mtk-executive::rmpl-model
                                      :env rmpl:*environment*
                                      :model (find-symbol (string :test-model)
                                                          (rmpl/package:find-package rmpl-package-name))))


           (kirk-context (mtk-executive:make-execution-context
                          kirk kirk-model kirk-goal kirk-init nil))
           (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))



           (bridge-fn (lambda (qsp)
                                 (send-plan kirk-context qsp
                                            dispatcher-url))))
    (when dispatcher-url
      (setf (kirk-v2/planner::planner-model-modification-preamble kirk-planner) bridge-fn))
    (format t "out file: ~S~%" out-file)
    (if out-file
        (odo:serialize-to-file (mtk-executive:simple-executive-planner-next-plans kirk-planner) out-file)
        (mtk-executive:simple-executive-planner-next-plans kirk-planner))))
