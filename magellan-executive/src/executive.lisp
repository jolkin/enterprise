(in-package #:magellan-executive)

(defclass magellan-executive (exec:simple-executive) ())

(exec:define-executive-class magellan-executive (exec:simple-executive)
  ())

(defclass magellan-planner ()
  ((state-plan
    :initarg :state-plan)
   (donep
    :initform nil)
   (context
    :initform nil
    :accessor context-of)))

(defclass magellan-dispatcher ()
  ((context
    :initarg :context
    :accessor context-of)))


(defmethod make-execution-context ((executive magellan-executive)
                                           model goal exogenous-plan callback &key)
  (list goal exogenous-plan model))

(defmethod simple-executive-make-planner ((executive magellan-executive) context &key)
  (make-instance 'magellan-planner :state-plan (exec:state-plan-of (exec:goal-of context))
                                     :context context))

(defmethod simple-executive-planner-next-plans ((planner magellan-planner) &key)
  ())

(defmethod simple-executive-make-dispatcher ((executive magellan-executive) context)
  ;;0(break "making dispatcher")
  (make-instance 'magellan-dispatcher
                 :context context))

;; Assume goal is provided as an Odo object or string
;; Assume exo-plan and model are both strings (JSON objects or pathnames)
(defmethod execute-plan! ((dispatcher magellan-dispatcher) plan &key
                                                                  (endpoint "http://128.30.27.209:1519/execution/start"))
  (destructuring-bind (goal exo-plan model) (context-of dispatcher)
    (print "endpoint:")
    (print endpoint)
    ;;(break "executing")
    (let* ((goal-string (if (stringp plan) plan (odo:serialize-list-to-string plan)))
           (goal-backquoted (cl-ppcre:regex-replace-all "\"" goal-string "\\\""))
           (exo-backquoted (cl-ppcre:regex-replace-all "\"" exo-plan "\\\""))
           (content-data (format nil "{\"goalPlan\": \"~a\", \"exoPlan\": \"~a\", \"model\": \"~a\"}"
                                 goal-backquoted exo-backquoted model))
           (response (dex:request endpoint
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


;; Example Usage
;; (defun example-execution (goal exo-plan model)
;;   (let* ((magellan (make-instance 'magellan-executive))
;;          (context (make-execution-context magellan model goal exo-plan nil))
;;          (dispatcher (simple-executive-make-dispatcher magellan context)))
;;     (execute-plan! dispatcher nil)))


;; (defun test-get ()
;;   (let* ((endpoint "http://128.30.27.209:1519/test")
;;          (response (dex:get endpoint)))
;;     response))

;; (defun test-post ()
;;   (dex:request "http://128.30.27.209:1519/test"
;;                       :method :post 
;;                       :headers '(("Content-Type" . "application/json"))
;;                       :content "{\"clientName\":\"Postman\",
;;                         \"clientEmail\": \"pete@example.com\"}" 
;;                       :verbose t
;;                       :keep-alive nil))
