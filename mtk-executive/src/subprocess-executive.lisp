(in-package #:mtk-executive)

(define-executive-class subprocess-executive (simple-executive)
  ((command
    :initarg :command
    :initform #'(lambda (&key start-event-id end-event-id)
                  (cons "echo" (list (format nil "I would have run a command with: ~A, ~A" start-event-id end-event-id))))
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

(defmethod make-execution-context :before ((executive subprocess-executive)
                                           model goal exogenous-plan callback &key)
  (unless (typep goal 'state-plan-goal)
    (error "SUBPROCESS-EXECUTIVE can only handle state plan goals."))
  (unless (null model)
    (error "SUBPROCESS-EXECUTIVE cannot handle models."))
  (unless (null exogenous-plan)
    (error "SUBPROCESS-EXECUTIVE cannot handle exogenous plans."))
  (let ((state-plan (state-plan-of goal)))
    (unless (= 1 (length (odo:goal-episode-list state-plan)))
      (error "SUBPROCESS-EXECUTIVE cannot handle state plans with more than one episode."))))

(defclass subprocess-planner ()
  ((state-plan
    :initarg :state-plan)
   (donep
    :initform nil)))

(defmethod simple-executive-make-planner ((executive subprocess-executive) context &key)
  (make-instance 'subprocess-planner :state-plan (state-plan-of (goal-of context))))

(defmethod simple-executive-planner-next-plans ((planner subprocess-planner) &key)
  (if (slot-value planner 'donep)
      nil
      (prog1 (list (slot-value planner 'state-plan))
        (setf (slot-value planner 'donep) t))))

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

(defmethod execute-plan! ((context subprocess-context) plan &key event-id callback)
  "Execute a subprocess synchronously for a given free event. The start and end events of the episode
   associated with the event will be passed to the `COMMAND' lambda of the executive. Will raise an
   error if the exit code of the subprocess is not 0.

   The `event-id' and the start event of the episode in the state-plan should (likely) be the same.

   The reason we include an episode with end events is for the case that executing a free event is
   followed up by receiving a contingent event. We not only need to tell the agent what free event
   to execute to start the episode, we also need to include the name of the contingent event so it
   knows how to tell us when the episode ends. For example, imagine the driver is sending commands
   to a manipulator. The free start event would trigger the start of a motion, while the end
   contingent event would signal the end of the motion. With RMPL, there's no guarantee that the
   names of the start and end events in this episode are related, so we need to explicitly tell the
   driver the name of the event we're expecting to observe when the motion is complete.

   Returns `t' when execution is successful, else it should raise an error if the subprocess fails."
  (let* ((ep (first (odo:goal-episode-list plan)))
         (start-event-id (odo:name (odo:start-event ep)))
         (end-event-id (odo:name (odo:end-event ep)))

         (command-parts (funcall (command-of context)
                                 :start-event-id start-event-id
                                 :end-event-id end-event-id))

         ;; execute the subprocess synchronously
         (process-result (sb-ext:run-program (car command-parts) (cdr command-parts)
                                             :search t :wait t :output (output-of context)))
         (success-p (equal (sb-ext:process-exit-code process-result) 0)))

    (unless success-p
      (error (format nil "Subprocess error ~A from '~A'~%" (sb-ext:process-exit-code process-result) command-parts)))

    ;; confirm the execution
    (funcall callback :event-id event-id)

    ;; optionally inform the execution context that this event was executed
    (send-message context
                  (make-instance 'event-executed-message
                                 :event-name event-id
                                 :time (clock-timestamp (clock-of (executive-of context))))))

  t)
