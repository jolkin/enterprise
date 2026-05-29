(in-package #:mtk-executive)

(defsection @mtk-executive-wrappers-accepting (:title "Accepting Executive Wrapper")
  "This executive wrapper is meant to be used primarily for testing and
debugging pruposes. It simply wraps another executive and begins dispatching
the first plan it produces."
  (accepting-executive class))

(defclass accepting-executive (executive)
  ((executive
    :initarg :executive
    :reader accepting-executive-executive)))

(defclass accepting-execution-context (execution-context)
  ((context
    :initarg :context
    :reader accepting-execution-context-context)))

(defgeneric accepting-callback (context event real-callback))

(defmethod accepting-callback ((context accepting-execution-context) event real-callback)
  (funcall real-callback context event))

(defmethod accepting-callback ((context accepting-execution-context) (event plan-found-message)
                               real-callback)
  (call-next-method)
  (execute-plan! (accepting-execution-context-context context) (plan-found-message-plan event)))

(defmethod make-execution-context ((executive accepting-executive) model goal exogenous-plan callback
                                   &rest keys
                                   &key &allow-other-keys)
  (let ((context (make-instance 'accepting-execution-context)))
    (setf (slot-value context 'context)
          (apply #'make-execution-context
                 (accepting-executive-executive executive)
                 model
                 goal exogenous-plan (lambda (_ e)
                                       (declare (ignore _))
                                       (accepting-callback context e callback))
                 keys))
    context))

(defmethod join-context ((context accepting-execution-context))
  (join-context (accepting-execution-context-context context)))

(defmethod start-planning! ((context accepting-execution-context))
  (start-planning! (accepting-execution-context-context context)))
