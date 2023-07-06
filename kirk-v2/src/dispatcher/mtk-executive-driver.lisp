(in-package #:kirk-v2/dispatcher)

(defclass mtk-executive-event-driver (dispatch-driver)
  ((%context
    :initarg :context
    :reader context-of)
   (%child-executive
    :initarg :child-executive
    :reader child-executive-of)
   (%child-contexts-ht
    :initform (make-hash-table :test #'equal)
    :reader child-contexts-ht-of)))

(defclass child-context ()
  ((%state-plan
    :initarg :state-plan
    :reader state-plan-of)
   ;; TODO what is this supposed to be doing? initializing the context?
   (%thunk
    :initform #'(lambda (&key time events) (declare (ignore time events)))
    :accessor thunk-of)
   (%context
    :initarg :context
    :accessor context-of)))

(defun child-context-of (driver event)
  (gethash event (child-contexts-ht-of driver)))

(defun (setf child-context-of) (value driver event)
  "Params:
    - event is an odo:event"
  (setf (gethash (odo:name event) (child-contexts-ht-of driver))
        value))

(defun make-event-state-plan (start-or-end name args)
  (odo:make-state-plan :start-event (odo:make-event :name (list start-or-end (list* name args)))))

(defun make-episode-state-plan (episode)
  (odo:make-state-plan :goal-episodes (list episode)))

(defun make-child-context (driver state-plan event)
  (let* ((child-context (make-instance 'child-context
                                       :state-plan state-plan))
         (real-context
           (exec:make-execution-context
            (child-executive-of driver)
            nil
            (make-instance 'exec:state-plan-goal :state-plan state-plan)
            nil
            (lambda (context message)
              (declare (ignore context))
              (typecase message
                (exec:event-executed-message
                 (exec:send-message (context-of driver)
                                    (make-instance 'exec:event-executed-message
                                                   :time (exec:time-of message)
                                                   :event-name (odo:name event)))
                 (funcall (thunk-of child-context)
                          :time (exec:time-of message)
                          :events event)))))))
    (setf (context-of child-context) real-context)
    child-context))

(defmethod initialize-instance :after ((driver mtk-executive-event-driver) &key plan)
  ;; Go through the plan, extract every episode corresponding to an
  ;; activity. Then create a context for each of them in the child.
  (dolist (ep (odo:goal-episode-list plan))
    (let ((activity-name (odo:activity-name ep))
          (activity-args (odo:activity-args ep)))
      (unless (null activity-name)
        (let ((start-event (odo:start-event ep))
              (end-event (odo:end-event ep))
              (state-plan (make-episode-state-plan ep)))
          ;; FIXME: This only works if each event is attached to at most one
          ;; episode.

          (setf (child-context-of driver start-event)
                (make-child-context driver state-plan start-event))
          ;; (setf (child-context-of driver end-event)
          ;;       (make-child-context driver state-plan end-event))
          )))))

(defmethod dispatch! ((driver mtk-executive-event-driver) (item batch-dispatch-events)
                      time thunk)
  "DEPRECATED"
  (let ((immediately-executed-events ()))
    (dolist (event (events-of item))
      (let ((child-context (child-context-of driver event)))
        (if (null child-context)
            (let ((msg-to-parent (make-instance 'exec:event-executed-message
                                                :time time
                                                :event-name (odo:name event))))
              (exec:send-message (context-of driver) msg-to-parent)
              (push event immediately-executed-events))
            (progn
              (setf (thunk-of child-context) thunk)
              (exec:execute-plan! (context-of child-context)
                                  (state-plan-of child-context))))))
    (unless (null immediately-executed-events)
      (funcall thunk :events immediately-executed-events :time time))))

(defmethod confirm-execution! :after ((driver mtk-executive-event-driver) events)
  ())

(defmethod execute-now! ((driver mtk-executive-event-driver) (item batch-dispatch-events))
  "Send 1+ events to a child executive to be executed. We assume that any events being executed by
   the child executive are real events.

   Returns a list of events that were actually executed by the child executive."
  (let ((immediately-executed-events ())
        (child-executed-events ())
        (time (exec:clock-timestamp (clock-of driver))))

    (dolist (event (events-of item))
      (format uiop:*stdout* "DRIVER event ~A~%" event)
      (let ((child-context (child-context-of driver event)))

        (format uiop:*stdout* "DRIVER context ~A~%" child-context)

        (if (or (null child-context) (simulate-p driver))
            ;; trivially tell the parent the event is executed if there is no child context or we're
            ;; simulating a run
            (let ((msg-to-parent (make-instance 'exec:event-executed-message
                                                :time time
                                                :event-name event)))
              (exec:send-message (context-of driver) msg-to-parent)
              (push event immediately-executed-events))

            ;; execute the event in the context of the child executive. the callback will inform the
            ;; parent when the events are confirmed and the schedule can be updated
            (let ((execution-success-p
                    (exec:execute-plan! (context-of child-context)
                                        (state-plan-of child-context)
                                        :event-id event
                                        :callback #'(lambda (&key event-id)
                                                      (confirm-execution! driver (list event-id))))))
              (when execution-success-p
                (push event child-executed-events))))))

    ;; this updates the schedule right away for events without a child context
    (unless (null immediately-executed-events)
      (confirm-execution! driver immediately-executed-events))

    child-executed-events))

(defmethod execute-now! :around ((driver mtk-executive-event-driver) (item batch-dispatch-events))
  "If this Kirk has peer agents, let them know when free (and real) events were executed. Connection
   errors are logged but ignored"
  (let* ((executed-events (call-next-method))
         (peer-addresses (peer-addresses-of driver))
         (my-address (address-of driver))
         (receivers (alex:flatten (list peer-addresses my-address))))
    (unless (or (null executed-events) (null peer-addresses))
      ;; we successfully executed 1+ events and peers want to know about them
      (loop :for peer-address :in peer-addresses
            :do (progn
                  (format t "Sending peer ~A observation of ~A~%" peer-address executed-events)
                  (handler-case
                      (multiple-value-bind (body status-code headers uri stream must-close reason-phrase)
                          (drakma:http-request peer-address
                                               :method :post
                                               :content-type "application/json"
                                               :content (jsown:to-json
                                                         (jsown:new-js
                                                           ("event-ids" executed-events)
                                                           ("receivers" receivers)))
                                               :redirect t
                                               :want-stream nil)

                        (declare (ignore body headers uri stream must-close reason-phrase))

                        (when (> status-code 299)
                          (cl-ansi-text:with-color (:yellow :effect :bright)
                            (format t "Received status code ~A sending events ~A to peer ~A (ignored)~%" status-code executed-events peer-address))))

                    (error (e)
                      (cl-ansi-text:with-color (:yellow :effect :bright)
                        (format t "Error sending events ~A to peer ~A: ~A (ignored)~%" executed-events peer-address e)))))))))
