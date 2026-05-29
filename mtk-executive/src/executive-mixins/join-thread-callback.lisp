(in-package #:mtk-executive)

(defsection @mtk-executive-executive-mixins-join-thread-callback
    (:title "Run Callback on Join Thread")
  "This section defines an execution context mixin that makes it easy to call
the user's callback on the thread where the executive is joined."
  (join-thread-callback-executive-mixin class)
  (join-thread-callback-context-mixin class))

(defclass join-thread-callback-executive-mixin ()
  ())

(defclass join-thread-callback-context-mixin ()
  ((lock
    :initform (bt:make-lock)
    :documentation "The lock to make concurrent access safe.")
   (cv
    :initform (bt:make-condition-variable)
    :documentation "The condition variable to notify the main thread that the
callback queue can be pumped.")
   (callback-queue
    :initform nil
    :documentation "The list of pending callbacks to be sent to the main thread.")
   (true-callback
    :initarg :true-callback
    :documentation "The user's function which should be called on the same
thread as JOIN-CONTEXT.")))

(defun join-thread-callback-mixin-callback (context event)
  (with-slots (lock cv callback-queue) context
    (bt:with-lock-held (lock)
      (push event callback-queue)
      (bt:condition-notify cv))))

(defmethod make-execution-context :around ((executive join-thread-callback-executive-mixin)
                                           model goal exogenous-plan callback
                                           &rest args
                                           &key callback-on-join-thread-p)
  (if callback-on-join-thread-p
      (let ((context
              (apply #'call-next-method executive model goal exogenous-plan
                     'join-thread-callback-mixin-callback
                     (alexandria:remove-from-plist args :callback-on-join-thread-p))))
        (setf (slot-value context 'true-callback) callback)
        context)
      (call-next-method)))

(defmethod join-context ((context join-thread-callback-context-mixin))
  (if (slot-boundp context 'true-callback)
      (with-slots (lock cv callback-queue true-callback) context
        (bt:with-lock-held (lock)
          (loop
            (dolist (event (reverse callback-queue))
              (funcall true-callback context event)
              (when (typep event 'context-finished-message) (return-from join-context t)))
            (setf callback-queue nil)
            (bt:condition-wait cv lock :timeout 1d-1))))
      (call-next-method)))
