(in-package #:mtk-executive)

(defsection @mtk-executive-echo-executive (:title "Echo Executive")
  "An echo executive is a very simple executive that has no planner and (at
the moment) can only dispatch plans consisting of a single event. It
immediately reports success."
  (echo-executive class))

(define-executive-class echo-executive (simple-executive)
  ())

(defclass echo-planner ()
  ((state-plan
    :initarg :state-plan)
   (donep
    :initform nil)))

(defclass echo-dispatcher ()
  ((context
    :initarg :context)))

(defmethod make-execution-context :before ((executive echo-executive)
                                           model goal exogenous-plan callback &key)
  (unless (typep goal 'state-plan-goal)
    (error "ECHO-EXECUTIVE can only handle state plan goals."))
  (unless (null model)
    (error "ECHO-EXECUTIVE cannot (yet?) handle models."))
  (unless (null exogenous-plan)
    (error "ECHO-EXECUTIVE cannot (yet?) handle exogenous plans."))
  (let ((state-plan (state-plan-of goal)))
    (unless (= 1 (length (odo:event-list state-plan)))
      (error "ECHO-EXECUTIVE cannot (yet) handle state plans with more than one event."))))

(defmethod simple-executive-make-planner ((executive echo-executive) context &key)
  (make-instance 'echo-planner :state-plan (state-plan-of (goal-of context))))

(defmethod simple-executive-planner-next-plans ((planner echo-planner) &key)
  (if (slot-value planner 'donep)
      nil
      (prog1 (list (slot-value planner 'state-plan))
        (setf (slot-value planner 'donep) t))))

(defmethod simple-executive-make-dispatcher ((executive echo-executive) context)
  (make-instance 'echo-dispatcher
                 :context context))

(defmethod execute-plan! ((dispatcher echo-dispatcher) plan &key event-name callback)
  ;; `plan' is untrustworthy if coming from `kirk-v2/dispatcher:mtk-executive-driver'
  (declare (ignore plan))
  (let ((context (slot-value dispatcher 'context)))
    (send-message context
                  (make-instance 'event-executed-message
                                 :event-name event-name
                                 :time (clock-timestamp (clock-of (executive-of context)))))

    ;; confirm the execution
    (funcall callback :event-id event-name))
  t)
