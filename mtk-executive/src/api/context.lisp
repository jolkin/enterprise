(in-package #:mtk-executive)

(defsection @mtk-executive-api-context (:title "Context API")
  "Contexts are bound to an executive and represent a planning and execution
session with that executive. All operations with a context are asynchronous.
Contexts are described by a goal, an exogenous plan, and a callback (used to
report messages back to the context initiator)."
  (execution-context class)
  (callback-of generic-function)
  (exogenous-plan-of generic-function)
  (goal-of generic-function)
  (model-of generic-function)
  (planning-state-of generic-function)
  (start-planning! generic-function)
  (pause-planning! generic-function)
  (resume-planning! generic-function)
  (stop-planning! generic-function)
  (join-context generic-function)
  (destroy-context! generic-function)

  (make-execution-context generic-function)
  (execute-plan! generic-function)

  (execution-context-message class)
  (time-of generic-function)

  (error-message class)
  (error-message-of generic-function)

  (simple-error-message class)

  (planning-message class)
  (plan-found-message class)
  (plan-found-message-plan generic-function)
  (plans-exhausted-message class)
  (planning-finished-message class)
  (malformed-plan-request-message class)
  (simple-malformed-plan-request-message class)
  (planning-time-exceeded-message class)
  (planning-error-message class)
  (simple-planning-error-message class)

  (execution-message class)
  (execution-started-message class)
  (execution-started-message-plan (reader execution-started-message))
  (event-executed-message class)
  (event-name-of (reader event-executed-message))
  (execution-finished-message class)
  (execution-finished-message-plan (reader execution-finished-message))

  (context-finished-message class))


;;; * Contexts

(defclass execution-context ()
  ()
  (:documentation
   "An execution context is bound to an executive and represents a planning and
execution task. An abstract class; do not instantiate directly."))

(defgeneric callback-of (context)
  (:documentation "Returns the callback used to report messages back to the
caller for this CONTEXT."))

(defgeneric model-of (context)
  (:documentation
   "The model used by the executive."))

(defgeneric goal-of (context)
  (:documentation "The goal to be achieved during the operation of this
CONTEXT."))

(defgeneric exogenous-plan-of (context)
  (:documentation "The exogenous plan outside the control of the executive."))

(defgeneric planning-state-of (context)
  (:documentation "Returns the current planning state of the CONTEXT. Can be
one of:

- :NOT-STARTED
- :PLANNING
- :PAUSED
- :FINISHED"))

;; It's tempting to use (setf (planning-state-of context) :SOMETHING). However,
;; SETF should return :SOMETHING, meaning that we have no way to know if the
;; transition worked other than signaling an error.
(defgeneric start-planning! (context)
  (:documentation
   "Tell the executive to begin planning in CONTEXT if PLANNING-STATE-OF
CONTEXT is :NOT-STARTED."))

(defgeneric pause-planning! (context)
  (:documentation
   "Tell the executive to pause planning in CONTEXT if PLANNING-STATE-OF
CONTEXT is :PLANNING."))

(defgeneric resume-planning! (context)
  (:documentation
   "Tell the executive to resume planning in CONTEXT if PLANNING-STATE-OF
CONTEXT is :PAUSED."))

(defgeneric stop-planning! (context)
  (:documentation
   "Tell the executive to stop planning and that it will not be restarted."))

(defgeneric make-execution-context (executive model goal exogenous-plan callback &key)
  (:documentation
   "Make an EXECUTION-CONTEXT for EXECUTIVE with MODEL, GOAL, EXOGENOUS-PLAN, and
CALLBACK. CALLBACK must accept two arguments: the execution-context and the
message. Executives are permitted to extend this with keyword arguments."))

(defgeneric execute-plan! (context plan &key)
  (:documentation "Tell the executive to begin execution of PLAN.

Executives are permitted to extend this with keyword arguments."))

(defgeneric join-context (context)
  (:documentation
   "Block execution of the current thread until the CONTEXT has finished."))

(defgeneric destroy-context! (context)
  (:documentation
   "Tell the CONTEXT that we are done with it. CONTEXT should emit a
CONTEXT-FINISHED-MESSAGE."))


;;; Messages

(defgeneric time-of (message)
  (:documentation
   "Return the time at which MESSAGE was sent."))

(defclass execution-context-message ()
  ((time
    :initarg :time
    :initform (error ":TIME must be supplied.")
    :reader time-of
    :documentation
    "A LOCAL-TIME:TIMESTAMP instance saying when the message was produced."))
  (:documentation
   "Base class for any message reported to the user via a callback. Do not
instantiate directly."))

(defmethod initialize-instance :after ((message execution-context-message) &key time)
  (when (stringp time)
    (setf (slot-value message 'time) (local-time:parse-timestring time))))

(defclass error-message ()
  ()
  (:documentation
   "Base class for any message that signifies an error. Do not instantiate
directly."))

(defgeneric error-message-of (error-message)
  (:documentation
   "A string containing the error message of ERROR-MESSAGE"))

(defclass simple-error-message (error-message)
  ((message
    :initarg :message
    :reader error-message-of))
  (:documentation
   "Base class for any message that signifies an error. Do not instantiate
directly."))

;;; Planning messages

(defclass planning-message (execution-context-message)
  ()
  (:documentation
   "Base class for any message produced from the planning phase. Do not
instantiate directly."))

(defgeneric plan-found-message-plan (message)
  (:documentation
   "Returns the plan found by the executive for MESSAGE."))

(defclass plan-found-message (planning-message)
  ((plan
    :initarg :plan
    :reader plan-found-message-plan))
  (:documentation
   "An message representing that a plan has been found."))

(defclass plans-exhausted-message (planning-message)
  ()
  (:documentation
   "An message representing that all plans have been produced."))

(defclass planning-finished-message (planning-message)
  ()
  (:documentation
   "An message representing that planning has completed."))

(defclass malformed-plan-request-message (error-message planning-message)
  ()
  (:documentation
   "An message representing that an incorrectly formed plan request was
receieved, e.g. missing data, or incorrect form of goal."))

(defclass simple-malformed-plan-request-message (simple-error-message malformed-plan-request-message)
  ()
  (:documentation
   "An message representing that an incorrectly formed plan request was
receieved, e.g. missing data, or incorrect form of goal."))

(defclass planning-time-exceeded-message (planning-message)
  ()
  (:documentation
   "An message representing that the planning time limit was reached."))

(defclass planning-error-message (error-message planning-message)
  ()
  (:documentation
   "An message representing an unexpected error occurred."))

(defclass simple-planning-error-message (simple-error-message planning-error-message)
  ()
  (:documentation
   "An message representing an unexpected error occurred."))

;;; Execution messages

(defclass execution-message (execution-context-message)
  ()
  (:documentation
   "Base class for any message produced from the execution phase. Do not
instantiate directly."))

(defclass execution-started-message (execution-message)
  ((plan
    :initarg :plan
    :reader execution-started-message-plan
    :documentation
    "The plan that is currently being executed.")))

;; I considered adding PLAN to this. That's because we eventually want to
;; support changing the plan that is being executed, in response to user
;; modification or environment changes. And we want to know which plan an event
;; came from. I decided not to because I think it chould be guaranteed that the
;; callback produces messages in the order sent by the executive, so changing
;; the plan would result in another EXECUTION-STARTED-MESSAGE (or another
;; message type), so you can robustly track the current plan that way.
(defclass event-executed-message (execution-message)
  ((event-name
    :initarg :event-name
    :reader event-name-of))
  (:documentation
   "An event has been executed."))

(defclass execution-finished-message (execution-message)
  ((plan
    :initarg :plan
    :reader execution-finished-message-plan
    :documentation
    "The plan that is currently being executed.")))

;;; Terminal message

(defclass context-finished-message (execution-message)
  ()
  (:documentation
   "The execution context has finished."))
