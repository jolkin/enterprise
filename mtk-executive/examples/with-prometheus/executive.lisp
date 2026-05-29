(in-package #:examples)

(exec:define-executive-class prometheus-executive (exec:simple-executive)
  ())

(defclass prometheus-planner ()
  ((state-plan
    :initarg :state-plan)
   (donep
    :initform nil)
   (context
    :initform nil
    :accessor context-of)))

(defclass prometheus-dispatcher ()
  ((context
    :initarg :context)))

;; create a counter for the number of plans executed when this executive is
;; instantiated
(defmethod initialize-instance :after ((executive prometheus-executive) &key)
  (exec:initialize-counter executive :name "contexts_created_total"
                                     :help "Number of contexts created"
                                     :labels '("typep"))
  (exec:initialize-counter executive :name "plans_executed_total"
                                     :help "Number of plans executed"
                                     :labels '("event_name"))
  (exec:initialize-histogram executive :name "planning_duration"
                                       :help "Duration per plan generation"
                                       :labels '("donep")
                                       :buckets '(10 25 50 75 100 250 500 750 1000 1500 2000 3000)))

(defmethod make-execution-context :before ((executive prometheus-executive)
                                           model goal exogenous-plan callback &key)
  (exec:counter.inc executive :name "contexts_created_total" :labels (list "TODO"))
  (unless (typep goal 'state-plan-goal)
    (error "PROMETHEUS-EXECUTIVE can only handle state plan goals."))
  (unless (null exogenous-plan)
    (error "PROMETHEUS-EXECUTIVE cannot handle exogenous plans."))
  (let ((state-plan (state-plan-of goal)))
    (unless (= 1 (length (odo:state-plan-event-list state-plan)))
      (error "PROMETHEUS-EXECUTIVE cannot handle state plans with more than one event."))))

(defmethod simple-executive-make-planner ((executive prometheus-executive) context &key)
  (make-instance 'prometheus-planner :state-plan (state-plan-of (goal-of context))
                                     :context context))

(defmethod simple-executive-planner-next-plans ((planner prometheus-planner) &key)
  (let* ((context (context-of planner))
         (executive (exec:executive-of context))
         (is-done (string (slot-value planner 'donep)))
         (mylabels (list is-done)))
    ;; time how long it takes to perform a planning cycle
    (exec:with-histogram.time executive (:name "planning_duration" :labels mylabels)
      (if (slot-value planner 'donep)
          nil
          (prog1 (list (slot-value planner 'state-plan))
            (setf (slot-value planner 'donep) t))))))

(defmethod simple-executive-make-dispatcher ((executive prometheus-executive) context)
  (make-instance 'prometheus-dispatcher
                 :context context))

(defmethod execute-plan! ((dispatcher prometheus-dispatcher) plan &key)
  (let* ((context (slot-value dispatcher 'context))
         (event-name (odo:event-name (odo:state-plan-start-event plan)))
         (executive (exec:executive-of context)))
    (exec:counter.inc executive :name "plans_executed_total" :labels (list event-name))
    (exec:send-message context
                       (make-instance 'event-executed-message
                                      :event-name event-name
                                      :time (clock-timestamp (clock-of (exec:executive-of context))))))
  t)
