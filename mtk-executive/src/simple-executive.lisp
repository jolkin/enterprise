(in-package #:mtk-executive)

(defsection @mtk-executive-simple-executive (:title "Simple Executive Helper")
  "This section defines a helper for executive implementors to make it easier
to get a new executive implementation off the ground and running. It provides
straightforward implementations of many classes. It assumes your executive is
composed of two distinct components: a planner and dispatcher. You must
implement several generic functions to describe how to instantiate each of
them.

In order to build an executive using these helpers, your executive class must
subclass SIMPLE-EXECUTIVE. Additionally, you must provide implementations of
SIMPLE-EXECUTIVE-MAKE-PLANNER, SIMPLE-EXECUTIVE-PLANNER-NEXT-PLANS, and
SIMPLE-EXECUTIVE-MAKE-DISPATCHER.

If you implement these, this logic will automatically implement threading for
you and many of the annoying things to implement (like pausing planning)."
  (simple-executive class)
  (simple-executive-pausable-planner-mixin class)
  (clock-of (reader simple-executive))

  (simple-execution-context-class generic-function)

  (send-message generic-function)

  (simple-executive-make-planner generic-function)
  (simple-executive-planner-next-plans generic-function)

  (simple-executive-make-dispatcher generic-function))

(defclass simple-executive (executive join-thread-callback-executive-mixin simple-prometheus-mixin)
  ((name
    :type string
    :initarg :name
    :initform "NO-NAME"
    :reader executive-name)
   (clock
    :initarg :clock
    :initform (make-clock :wall-clock)
    :reader clock-of)
   (verbose
    :initarg :verbose
    :initform nil
    :documentation "Log extra debug information"))
  (:documentation
   "A \"simple\" executive consisting of a planner and a dispatcher. When
instantiated, a clock and a dispatch driver must be provided."))

(defmethod initialize-instance :after ((exec simple-executive) &key clock)
  (with-slots ((clock-slot clock)) exec
    (setf clock-slot (make-clock clock))
    (initialize-counter exec :name "contexts_created_total"
                             :help "Number of contexts")
    (initialize-counter exec :name "plans_executed_total"
                             :help "Number of plans executed"
                             :labels '("event_name"))
    (initialize-histogram exec :name "planning_duration"
                               :help "Duration per plan generation"
                               :labels '("donep")
                               :buckets '(10 25 50 75 100 250 500 750 1000 1500 2000 3000))))

(defgeneric receive-event! (context data clock)
  (:documentation
   "Some external service is letting the executive know about an exogenous event")
  (:method (context data clock)
    ;;(print "in mtk-exec receive event")
    ;;(break "in mtk receive event")
    (format t data)))

(defgeneric simple-execution-context-class (executive)
  (:documentation
   "Return a class designator for the execution context class for EXECUTIVE.")
  (:method ((executive simple-executive))
    'simple-execution-context))

(defmethod make-execution-context ((executive simple-executive) model goal exogenous-plan callback
                                   &key)
  (make-instance (simple-execution-context-class executive)
                 :executive executive
                 :model model
                 :goal goal
                 :exogenous-plan exogenous-plan
                 :callback callback))

(defmethod make-execution-context :after ((executive simple-executive) model goal exogenous-plan callback
                                          &key)
  "After creating a context, increment the count"
  (counter.inc executive :name "contexts_created_total"))

(defclass simple-execution-context (execution-context join-thread-callback-context-mixin)
  ((executive
    :initarg :executive
    :reader executive-of
    :documentation "The executive to which the context belongs.")
   (%callback-lock
    :initform (bt:make-lock)
    :reader callback-lock-of
    :documentation "Lock around calling the callback. Use primarily to ensure
that no other messages are sent after a context finished message.")
   (callback
    :initarg :callback
    :accessor callback-of
    :documentation "The function to be called when the executive produces
events related to this context.")
   (model
    :initarg :model
    :reader model-of
    :documentation "The model of the world used by the executive.")
   (goal
    :initarg :goal
    :reader goal-of
    :documentation "The goal to be achieved by the executive.")
   (exogenous-plan
    :initarg :exogenous-plan
    :reader exogenous-plan-of
    :documentation "The exogneous plan outside the control of the executive.")
   (planner-preamble
    :initform nil
    :accessor planner-preamble-of
    :documentation "preamble to seed planners with if needed")
   (planner
    :accessor context-planner-of
    :documentation "The planner instance")
   (plans
    :initform (make-hash-table)
    :documentation "Table mapping plan ids to plans.")
   (last-id
    :initform -1
    :documentation "The id of the most recent plan.")
   (planner-thread
    :documentation "The thread in which the planner is running.")
   (dispatcher
    :accessor simple-execution-context-dispatcher)
   (dispatcher-thread
    :accessor simple-execution-context-dispatcher-thread)))

(defclass simple-executive-prometheus-planner-mixin ()
  ()
  (:documentation "Automatically hook this planner into Prometheus metrics collection"))

(defmethod has-prometheus-integration-p ((planner simple-executive-prometheus-planner-mixin))
  "Context is required for integrating the planner with Prometheus metrics"
  (if (context-of planner) t nil))

(defclass simple-executive-pausable-planner-mixin ()
  ((%state
    :initform :not-started)
   (%desired-state
    :initform :planning)
   (%lock
    :initform (bt:make-lock))
   (%cv
    :initform (bt:make-condition-variable)))
  (:documentation
   "This class should be mixed into any planner that doesn't natively support
pausing and resuming. It provides pause/resume capability, but only immediately
after plans have been produced."))

(defgeneric context-of (thing)
  (:documentation
   "Return the context of the {planner|dispatcher|executive}. Required for Prometheus metrics"))

(defgeneric send-message (context message)
  (:documentation
   "Send a message to CONTEXT'S callback function."))

(defmethod send-message ((context simple-execution-context) message)
  (bt:with-lock-held ((callback-lock-of context))
    (funcall (callback-of context) context message)
    (when (typep message 'context-finished-message)
      (setf (callback-of context)
            (lambda (context msg)
              (declare (ignore context))
              (warn "Attempted to send message ~S after context finished" msg))))))

(defun plan-callback (context plan)
  (with-slots (plans last-id) context
    (let ((id (incf last-id)))
      (setf (gethash id plans) plan)
      (send-message context (make-instance 'plan-found-message
                                           :plan plan
                                           :time (clock-timestamp
                                                  (clock-of (executive-of context))))))))

(defmethod initialize-instance :after ((context simple-execution-context) &key)
  (with-slots (planner dispatcher) context
    (setf planner (simple-executive-make-planner (executive-of context)
                                                 context)
          dispatcher (simple-executive-make-dispatcher (executive-of context)
                                                       context))))

(defmethod executive-execution-context-class ((executive simple-executive)
                                              goal exogenous-plan callback
                                              &key)
  'simple-execution-context)

(defmethod start-planning! ((context simple-execution-context))
  "Starts a new thread that loops until SIMPLE-EXECUTIVE-PLANNER-NEXT-PLANS
returns NIL."
  (unless (slot-boundp context 'planner-thread)
    (with-slots (planner planner-thread) context
      ;;(break "check planner")
      (setf planner-thread
            (bt:make-thread
             (lambda ()
               (loop
                 :for plans := (simple-executive-planner-next-plans planner)
                 :until (null plans)
                 :do (loop :for plan :in plans :do (plan-callback context plan)))
               (send-message context (make-instance 'planning-finished-message
                                                    :time (clock-timestamp
                                                           (clock-of (executive-of context))))))))))
  (values))

(defmethod planning-state-of ((context simple-execution-context))
  (with-slots (planner) context
    (planning-state-of planner)))

(defmethod pause-planning! ((context simple-execution-context))
  (with-slots (planner) context
    (pause-planning! planner)))

(defmethod resume-planning! ((context simple-execution-context))
  (with-slots (planner) context
    (resume-planning! planner)))

(defmethod stop-planning! ((context simple-execution-context))
  (with-slots (planner) context
    (stop-planning! planner)))

(defgeneric simple-executive-make-planner (executive context &key)
  (:documentation "Make a planner instance to achieve the CONTEXT's goal. Make
sure to set the context slot if you want Prometheus metrics."))

(defmethod initialize-instance :after ((planner simple-executive-prometheus-planner-mixin) &key)
  (if (not (has-prometheus-integration-p planner))
      (warn "Some Prometheus metrics will not work without a context slot on the planner")))

(defgeneric simple-executive-planner-next-plans (planner &key)
  (:documentation
   "Return a list of plans. This will be run on a dedicated thread."))

(defmethod simple-executive-planner-next-plans :around ((planner simple-executive-pausable-planner-mixin)
                                                        &rest args
                                                        &key)
  (with-slots (%state %desired-state %lock %cv) planner
    (when (eql %state :not-started)
      (setf %state :planning))
    (ecase %desired-state
      (:planning
       (setf %state :planning)
       (let ((results (call-next-method)))
         (when (null results)
           (setf %state :finished))
         results))
      (:finished
       (setf %state :finished)
       nil)
      (:paused
       (setf %state :paused)
       (bt:with-lock-held (%lock)
         (loop
           :while (eql %desired-state :paused)
           :do (bt:condition-wait %cv %lock)))
       (apply #'simple-executive-planner-next-plans planner args)))))

(defmethod simple-executive-planner-next-plans :around ((planner simple-executive-prometheus-planner-mixin)
                                                        &key)
  "Wrap plan generation in a timer to generate metrics for Prometheus"
  (if (not (has-prometheus-integration-p planner))
      (call-next-method)
      (let* ((context (context-of planner))
             (executive (executive-of context))
             (mylabels (list "status-TBD")))
        ;; time how long it takes to perform a planning cycle
        (with-histogram.time executive (:name "planning_duration" :labels mylabels)
          (call-next-method)))))

(defmethod planning-state-of ((planner simple-executive-pausable-planner-mixin))
  (with-slots (%state) planner
    %state))

(defmethod pause-planning! ((planner simple-executive-pausable-planner-mixin))
  (with-slots (%desired-state) planner
    (setf %desired-state :paused))
  (values))

(defmethod resume-planning! ((planner simple-executive-pausable-planner-mixin))
  (with-slots (%desired-state %lock %cv) planner
    (bt:with-lock-held (%lock)
      (setf %desired-state :planning)
      (bt:condition-notify %cv)))
  (values))

(defmethod stop-planning! ((planner simple-executive-pausable-planner-mixin))
  (with-slots (%desired-state %lock %cv) planner
    (bt:with-lock-held (%lock)
      (setf %desired-state :finished)
      (bt:condition-notify %cv)))
  (values))

(defgeneric simple-executive-make-dispatcher (executive context)
  (:documentation "Make a dispatcher instance that provides a blocking
implementation of EXECUTE-PLAN!"))

(defmethod execute-plan! ((context simple-execution-context) plan &rest args &key event-id callback)
  (declare (ignore event-id callback))
  (with-slots (dispatcher dispatcher-thread) context
    (setf dispatcher-thread
          (bt:make-thread (lambda ()
                            (let* ((exec (executive-of context))
                                   (clock (clock-of exec)))
                              (send-message context (make-instance 'execution-started-message
                                                                   :plan plan
                                                                   :time (clock-timestamp clock)))

                              (apply #'execute-plan! dispatcher plan args)
                              (send-message context (make-instance 'execution-finished-message
                                                                   :plan plan
                                                                   :time (clock-timestamp clock)))

                              (send-message context (make-instance 'context-finished-message
                                                                   :time (clock-timestamp clock)))

                              (if (has-prometheus-integration-p exec)
                                  (counter.inc exec :name "plans_executed_total" :labels (list "no-event"))))))))
  (values))

(defmethod destroy-context! ((context simple-execution-context))
  (stop-planning! context)
  (bt:make-thread (lambda ()
                    (send-message context (make-instance 'context-finished-message
                                                         :time (clock-timestamp (clock-of (executive-of context))))))))
