(in-package #:mtk-executive)

(define-executive-class subprocess-executive (echo-executive)
  ((command
    :initarg :command
    :initform #'(lambda (&key event-id) (cons "echo" (list (format nil "I would have run a command with: ~A" event-id))))
    :accessor command-of
    :documentation
    "Lambda that takes the `event-id' as the only argument and returns (cons `main-command' (list `other'
     `args')). Defaults to using `echo' to print the event-id.")
   (output
    :initarg :output
    :initform *standard-output*
    :reader output-of
    :documentation "Path to write subprocess output. Defaults to `stdout'"))
  (:documentation "Use dispatched events to trigger a subprocess"))

(defmethod format-command ((executive subprocess-executive) event-name)
  "Create the command to send to the subprocess"
  (format nil (command-of executive) event-name))

(defclass subprocess-dispatcher ()
  ((context
    :initarg :context)))

(defmethod simple-executive-make-dispatcher ((executive subprocess-executive) context)
  (make-instance 'subprocess-dispatcher
                 :context context))

(defmethod execute-plan! ((dispatcher subprocess-dispatcher) plan &key)
  (let ((context (slot-value dispatcher 'context)))
    (send-message context
                  (make-instance 'event-executed-message
                                 :event-name (odo:name (odo:start-event plan))
                                 :time (clock-timestamp (clock-of (executive-of context))))))
  t)

(defclass subprocess-context (simple-execution-context)
  ((command
    :initarg :command
    :initform nil
    :accessor command-of)
   (output
    :initarg :output
    :initform *standard-output*
    :reader output-of)))

(defmethod make-execution-context ((executive subprocess-executive)
                                   model goal exogenous-plan callback &key)
  (make-instance 'subprocess-context
                 :executive executive
                 :model model
                 :goal goal
                 :exogenous-plan exogenous-plan
                 :callback callback
                 :command (command-of executive)
                 :output (output-of executive)))

(defmethod execute-plan! ((context subprocess-context) plan &key event-name callback)
  "Execute a subprocess with the event name synchronously"
  ;; `plan' is untrustworthy if coming from `kirk-v2/dispatcher:mtk-executive-driver'
  (declare (ignore plan))
  (let* ((command-parts (funcall (command-of context)
                                 :event-id event-name))
         (output (output-of context)))

    ;; execute the subprocess synchronously
    (sb-ext:run-program (car command-parts) (cdr command-parts) :search t :wait t :output output)

    ;; confirm the execution
    (funcall callback :event-id event-name)

    ;; optionally inform the execution context that this event was executed
    (send-message context
                (make-instance 'event-executed-message
                               :event-name event-name
                               :time (clock-timestamp (clock-of (executive-of context))))))

  (values))
