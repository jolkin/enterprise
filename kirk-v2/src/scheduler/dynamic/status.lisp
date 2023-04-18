(in-package #:%kirk-v2/scheduler/dynamic)

(defstruct pending-ctg
  "Contingent event the scheduler is waiting to arrive"
  event-id
  lower
  upper)

(defun sched:pending-ctg-event-id (pc)
  (pending-ctg-event-id pc))

(defun sched:pending-ctg-lower (pc)
  (pending-ctg-lower pc))

(defun sched:pending-ctg-upper (pc)
  (pending-ctg-upper pc))

(defmethod sched:waiting-for-ctg ((scheduler sched:dynamic-scheduler))
  "Returns a list of `pending-ctg' that we're waiting to observe"

  (let ((enabled-events (get-enabled-events scheduler))
        (commitments (sched:get-commitments scheduler)))
    (enabled-ctg-events enabled-events commitments)))

(defun enabled-ctg-events (enabled-events commitments)
  "Find enabled contingent events and their bounds

   Returns (list (values ctg-event-name (list lower upper)))"
  (let ((time utils:+double-inf+)
        pending-ctg-events)

    (flet ((update-events (event-contingent-pair)
             (let* ((event-id (first event-contingent-pair))
                    (contingent-p (second event-contingent-pair))
                    (bounds (gethash event-contingent-pair commitments))
                    (lower (first bounds))
                    (upper (second bounds))
                    (event-time (if contingent-p upper lower)))

               (when (< event-time time)
                 (setf time event-time)
                 (setf pending-ctg-events nil))

               (when contingent-p
                 (setf pending-ctg-events
                       (append pending-ctg-events (list (make-pending-ctg :event-id event-id
                                                                          :lower lower
                                                                          :upper upper))))))))

      (loop :for event-contingent-pair :in enabled-events
            :do (update-events event-contingent-pair)))

    pending-ctg-events))

;; TODO what if we returned all outstanding ctg events? we could track how their bounds change during execution
