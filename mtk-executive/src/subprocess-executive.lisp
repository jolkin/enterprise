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

(defclass subprocess-context (execution-context)
  ((executive
    :initarg :executive
    :reader executive-of
    :documentation "The executive to which the context belongs.")
   (command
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
                 :command (command-of executive)
                 :output (output-of executive)))

(defmethod execute-plan! ((context subprocess-context) plan &key callback)
  "Execute a subprocess with the event name synchronously"
  (let* ((event-name (odo:name (odo:start-event plan)))
         ;; separate other odo state-plan stuff from the event name
         (start-or-end (string (car event-name)))
         (event-id (string (caadr event-name)))
         ;; the name the kirk scheduler expects to receive
         (kirk-event-id (format nil "+~A::~A+" event-id start-or-end))
         (command-parts (funcall (command-of context)
                                 :event-id kirk-event-id))
         (output (output-of context)))

    (format t "SUBPROCESS: actually executing: ~A~%" kirk-event-id)
    ;; TODO apparently we don't always get the events we need here :(
    ;; for free events following contingent events, the free events aren't in the state plan?
    ;; it's like created with the wrong state plan
    (format t "SUBPROCESS: events: ~A~%" (odo:event-list plan))

    ;; execute the subprocess synchronously
    (sb-ext:run-program (car command-parts) (cdr command-parts) :search t :wait t :output output)
    ;; (funcall callback :event-id event-id)
    (funcall callback :event-id (list kirk-event-id))
    ;; (send-message parent-context
    ;;               (make-instance 'event-executed-message
    ;;                              :event-name "+BREW-COFFEE::START+"
    ;;                              :time (clock-timestamp (clock-of (executive-of parent-context)))))
    )
  (values))
