;;;; A dynamic dispatcher largely based on event-dispatcher. A key difference is that we wait as
;;;; long as possible to send events to the driver. This allows contingent events to preempt free
;;;; event execution
;;;;
;;;; The scheduler follows the semantics of variable-delay controllability (VDC) checking in our
;;;; response to contingent events. The execution range of contingent events in the commitments is
;;;; not necessarily representative of the /possible/ range of observations. This is due to the
;;;; "worst-case scenario" behavior of VDC. As a result we:
;;;;
;;;; 1. Buffer contingent responses to their lower bounds (as given by the commitments)
;;;; 2. Imagine that contingent events occur at their upper bounds if we have not received an
;;;;    observation by then

(in-package #:kirk-v2/dispatcher)

(defclass dynamic-dispatcher (dispatcher)
  ((%scheduler
    :initarg :scheduler
    :initform nil
    :accessor scheduler-of
    :documentation "Dynamic scheduler. If provided, will override a given plan")
   (start-timestamp
    :initform nil
    :accessor start-timestamp-of
    :documentation "Track the start time of dispatching")
   (epsilon
    :initarg :epsilon
    :initform 0.01
    :reader epsilon-of
    :documentation
    "Used to compare current time with execution time for an event. We'll send a free event to the
     driver to be executed when it's within epsilon time units of its lower bound. An epsilon of 0
     will execute events at the exact lower bounds. You may want a small epsilon to account for a
     lag in execution, eg. from sending a ROS message or an HTTP POST.")
   (tolerance
    :initarg :tolerance
    :initform 0.1
    :reader tolerance-of
    :documentation "Will give this tolerance to the scheduler")
   (buffered-events
    :initform (make-hash-table :test #'equalp)
    :accessor buffered-events-of
    :documentation
    "{time: (list (event-id noop))} (`noop' will always be `t') Buffered contingent events that arrived early. Execute them later")
   (rted-invalidated-p
    :initform nil
    :writer invalidate-rted
    :reader rted-invalidated-p
    :documentation "Marks whether the current decision might have been preempted by a contingent event")
   (history
    :initform (make-hash-table :test #'equal)
    :accessor history-of
    :documentation
    "Maps events to the times at which they were dispatched to the driver. This is not the same as
     scheduler assignments!")
   (dispatched-event-noops
    :initform (make-hash-table :test #'equal)
    :accessor dispatched-event-noops-of
    :documentation "The event-noops the dispatcher has dispatched")
   (observations
    :initform nil
    :accessor observations-of
    :documentation "Ordered list of (list event-id elapsed-time) in the order that observations were made")
   (optimistic-p
    :initarg :optimistic
    :initform nil
    :reader is-optimistic
    :documentation
    "Should the dispatcher try to rewrite the VDC STNU after receiving early contingent events, with the
     goal of finding a new VDC STNU that is also controllable and has a shorter overall makespan.
     Defaults to `nil'")
   (done-p
    :initform nil
    :accessor done-p
    :documentation "Whether the dispatcher is done executing a plan")
   (verbose
    :initarg :verbose
    :initform nil
    :accessor verbosep
    :documentation "Display a lot of debug info")
   (%last-message
    :initform ""
    :accessor last-message
    :documentation "Track the last message printed so we don't spam the terminal with `print-when-verbose'"))
  (:documentation
   "An online dispatcher that sends events to a driver to be executed and updates a schedule as
    contingent events are observed. Assume the driver is the thing that's actually capable of
    sending instructions to an agent to be executed immediately. This dispatcher can differentiate
    between normal events and noop events. Noop events won't be sent to the driver, and will instead
    simply result in an updated schedule."))

(defmethod initialize-instance :after ((dispatcher dynamic-dispatcher) &key (plan nil))
  ;; only create a scheduler if one wasn't provided and we have a state plan
  (when (and (null (slot-value dispatcher '%scheduler))
             (not (null plan)))
    (init-scheduler dispatcher plan))

  ;; tell the clock how to run the dispatcher
  (let* ((status (make-dispatch-status)))
    (when (null (start-timestamp-of dispatcher))
      (set-start-timestamp dispatcher))
    (mtk-executive:register-tick (clock-of dispatcher)
                                 #'(lambda () (tick dispatcher status)))))

(defmethod init-scheduler ((dispatcher dynamic-dispatcher) plan)
  (when (null (slot-value dispatcher '%scheduler))
    (setf (slot-value dispatcher '%scheduler)
          (make-instance 'sched:dynamic-scheduler :state-plan plan
                                                  :output-command (output-command-of dispatcher)
                                                  :tolerance (tolerance-of dispatcher)
                                                  :verbose (verbosep dispatcher)))))

(defmethod distance-graph ((dispatcher dynamic-dispatcher))
  (sched:distances (scheduler-of dispatcher)))

(defmethod observe-event! ((dispatcher dynamic-dispatcher) event-id)
  "A contingent event has been seen and we need to update the schedule accordingly. Mark the
   current RTED invalidated

   Returns - bool success"
  (let* ((scheduler (scheduler-of dispatcher))
         (observations (observations-of dispatcher))
         (executed-events (slot-value scheduler '%KIRK-V2/SCHEDULER/DYNAMIC::executed-events))
         (optimistic-p (is-optimistic dispatcher))
         (clock (clock-of dispatcher))
         (elapsed-time (time:timestamp-difference (exec:clock-timestamp clock)
                                                  (start-timestamp-of dispatcher))))

    ;; TODO check that the event exists first
    (unless (gethash event-id (sched::events-of scheduler))
      (print-when-verbose dispatcher "No such event: ~A~%" event-id)
      (return-from observe-event! nil))

    (multiple-value-bind (success-p already-executed early-ctg-event)
        ;; (handler-case
        (update-schedule! dispatcher event-id elapsed-time)
          ;; (error (e)
            ;; (format t "DISP: Warning: schedule update ~A = ~a failed. Likely uncontrollable. ~A (ignored)~%" event-id elapsed-time e)))

      (when (and (not success-p)
                 (not early-ctg-event)
                 (not optimistic-p))
        ;; we couldn't make this observation
        (return-from observe-event! nil))

      ;; the user wants to try to rewrite the STNU
      (when (and early-ctg-event optimistic-p)
        ;; we'll try to create a new scheduler with the new STNU
        (print-when-verbose dispatcher "Attempting optimistic update with ~A at ~A~%" event-id elapsed-time)
        (let ((new-vdc-stnu (sched:rewrite-stnu scheduler event-id elapsed-time)))
          (if (not (null new-vdc-stnu))
              (multiple-value-bind (controllable-p fdc-stnu full-rev-graph gamma)
                  (sched:is-delay-controllable scheduler new-vdc-stnu)

                (declare (ignore full-rev-graph gamma))

                (setf success-p (or success-p controllable-p))

                (if controllable-p
                    ;; the new STNU is controllable! let's use it because it can't be any worse than the
                    ;; old one
                    (let* ((new-scheduler (make-instance 'sched:dynamic-scheduler
                                                         :vdc-stnu new-vdc-stnu
                                                         :tolerance (tolerance-of dispatcher)
                                                         :verbose (verbosep dispatcher)))
                           (commitments (sched:get-commitments new-scheduler))
                           (normalized-lower-bound-event-id (format nil "++LOWER-~A-REWOL++" event-id))
                           (normalized-lower-bound-event-time (first (gethash (list normalized-lower-bound-event-id nil) commitments))))

                      ;; get the new scheduler up to speed. this h-t of partial assignments won't
                      ;; include the ctg event that was just observed
                      (handler-bind ((error #'(lambda (e)
                                                (print-when-verbose dispatcher "Optimistic update failed: error while scheduling: ~A~%" e))))
                        (loop :for (prev-event-id prev-elapsed-time) :in observations
                              :unless (equal prev-event-id normalized-lower-bound-event-id)
                                :do
                                   (progn (print-when-verbose dispatcher "RESCHED: ~A~%" prev-event-id) (sched:update-schedule! new-scheduler prev-event-id prev-elapsed-time)))
                              ;; :else :do (format t "SKIPPED: ~A~%" prev-event-id))

                        ;; mark executed events as executed to handle case where ctg events with inf
                        ;; delay were marked executed but never assigned
                        (setf (slot-value new-scheduler '%KIRK-V2/SCHEDULER/DYNAMIC::executed-events)
                              (alex:copy-hash-table executed-events))

                        ;; (setf (gethash normalized-lower-bound-event-id (slot-value '%KIRK-V2/SCHEDULER/DYNAMIC::executed-events new-scheduler)) t)

                        ;; now that we're sure the new scheduler is good and up to speed, commit it
                        (setf (scheduler-of dispatcher) new-scheduler)

                        ;; in case the assignment to the old scheduler was buffered, update the
                        ;; schedule again for both the contingent event and its normalized lower
                        ;; bound. set the normalized lower bound to its lower bound. we aren't using
                        ;; the dispatcher method for `update-schedule!' because we want to be sure the
                        ;; new scheduler
                        (print-when-verbose dispatcher "Re-ran new STNU to the early event~%")
                        (update-schedule! dispatcher normalized-lower-bound-event-id normalized-lower-bound-event-time)
                        (update-schedule! dispatcher event-id elapsed-time)))

                    (print-when-verbose dispatcher "Optimistic update failed: not controllable~%")))
              (print-when-verbose dispatcher "Optimistic update failed: could not rewrite STNU~%"))))

      (setf (observations-of dispatcher)
            (append (observations-of dispatcher) (list (list event-id elapsed-time))))

      (setf )

      ;; we observed a contingent event, so we need to force the dispatcher to get a new RTED
      (when success-p
        (invalidate-rted t dispatcher))

      ;; save buffered events for later
      (when (and (not success-p)
                 (not (null early-ctg-event))
                 (not (member event-id (map 'list #'first (gethash early-ctg-event (buffered-events-of dispatcher))))))

        (print-when-verbose dispatcher "Buffering event ~A to time ~A~%"
                            event-id (round early-ctg-event))

        (setf (gethash (round early-ctg-event) (buffered-events-of dispatcher))
              (append (gethash (round early-ctg-event) (buffered-events-of dispatcher))
                      (list (list event-id t)))))

      ;; let the caller know whether scheduling worked
      success-p)))

(defmethod update-schedule! ((dispatcher dynamic-dispatcher) event-id elapsed-time)
  "Try to schedule an event

   Returns: (values recorded already-executed was-early)"
  (let ((scheduler (scheduler-of dispatcher)))
    (multiple-value-bind (recorded-p already-executed too-early too-late early-ctg-event inf-delay)
        (sched:update-schedule! scheduler event-id elapsed-time)

      (if (not recorded-p)
          (print-when-verbose dispatcher "~A not scheduled: ~A~%" event-id
                              (cond (already-executed "already executed")
                                    (too-early "too early")
                                    (too-late "too late")
                                    (inf-delay "γ = ∞")
                                    (early-ctg-event (format nil "buffering to ~A" early-ctg-event))))
          (progn
            ;; record that it was scheduled
            (setf (gethash event-id (history-of dispatcher)) elapsed-time)

            ;; record the observation
            (when (null (member event-id (observations-of dispatcher)
                                :test #'(lambda (a b) (equal a (first b)))))
              (setf (observations-of dispatcher)
                    (append (observations-of dispatcher) (list (list event-id elapsed-time)))))

            (print-when-verbose dispatcher "~A execution confirmed~%" event-id)))
      (values recorded-p already-executed early-ctg-event))))

(defmethod waiting? ((dispatcher dynamic-dispatcher))
  "Are we waiting for a contingent event to arrive? When can we expect them?

   Returns:
    (list (values event-name (list lower-bound upper-bound)))"
  (let ((scheduler (scheduler-of dispatcher)))
    (sched:waiting-for-ctg scheduler)))

(defmethod all-events ((dispatcher dynamic-dispatcher))
  "Get all the events in this temporal problem. Includes executed and unexecuted events. Events are
   not guaranteed to be listed in ascending temporal order.

   Returns a list of (list string contingent-p)"
  (alex:hash-table-keys (sched:get-commitments (scheduler-of dispatcher))))

(defmethod commitments ((dispatcher dynamic-dispatcher))
  (sched:get-commitments (scheduler-of dispatcher)))

(defstruct dispatch-status
  message
  next-rted)

(defmethod set-start-timestamp ((dispatcher dynamic-dispatcher))
  (let* ((clock (clock-of dispatcher))
         (start-stamp (exec:clock-timestamp clock)))

    (setf (start-timestamp-of dispatcher) start-stamp)))

(defmethod run-dispatcher ((dispatcher dynamic-dispatcher))
  "Ask the scheduler which events should be sent to the driver to be executed"
  ;; allocate a status object outside the dispatch loop
  (print "run-dispatcher")
  (let* ((status (make-dispatch-status)))

    (when (null (start-timestamp-of dispatcher))
      (set-start-timestamp dispatcher))

    (mtk-executive:register-tick (clock-of dispatcher)
                                 #'(lambda () (tick dispatcher status)))
    ;; this method needs to block mtk-executive:execute-plan!
    (loop :until (done-p dispatcher))))

(defmethod tick ((dispatcher dynamic-dispatcher) status)
  "The logic for deciding what to dispatch next. Use a mailbox to communicate with a driver. The
   procedure is as follows:

    1. See if we have a message from the driver confirming execution. If so, update the schedule
    2. Get the next decision. Make sure it's not too early and check we're not just waiting for
       the driver to tell us these events have been executed
    3. When we're within epsilon of the event's scheduled time, either:
        a. If a noop event, immediately update the schedule and unset the decision. Skip the driver
        b. If a normal event, send it to the driver to execute with a callback with instructions
           for sending a message confirming execution

   NOTE: time: we track times in absolute (clock) times, while we send times relative to the start
   event to the scheduler.

   Returns can-continue-p"
  (let* ((driver (driver-of dispatcher))
         (scheduler (scheduler-of dispatcher))
         (clock (clock-of dispatcher))
         (buffered-events (buffered-events-of dispatcher))
         (start-stamp (start-timestamp-of dispatcher))
         (elapsed-time (time:timestamp-difference (exec:clock-timestamp clock) start-stamp))
         event-noops-to-dispatch
         time-to-dispatch)

    ;; quit if there's nothing to do
    (when (not (sched:has-unexecuted-events-p scheduler))
      (print-when-verbose dispatcher "No unexecuted events remaining!~%")
      (setf (done-p dispatcher) t)
      (return-from tick nil))

    ;; handle RTED invalidation
    (when (rted-invalidated-p dispatcher)
      (setf (dispatch-status-next-rted status) nil)
      (invalidate-rted nil dispatcher))

    ;;; Step 1 - updating schedule after confirming execution from the driver

    ;; check the mailbox for messages from the driver
    (let ((new-message (safe-queue:mailbox-receive-message (mailbox-of dispatcher) :timeout 1f-2)))
      (when (not (null new-message))
        ;; keep track of the message
        (setf (dispatch-status-message status) new-message)

        ;; update the schedule accordingly
        (destructuring-bind (message-type &rest args) new-message
          (ecase message-type
            (:executed
             (progn
               (loop :for (event-ids execution-time) :in args
                     :do (loop :for event-id :in event-ids
                               :do
                                  ;; FYI `execution-time' is a timestamp. the scheduler uses time
                                  ;; relative to the start event, hence `elapsed-time'
                                  (let ((event-elapsed-time (time:timestamp-difference execution-time start-stamp)))
                                    (update-schedule! dispatcher event-id event-elapsed-time))))

               ;; invalidate next decision (if one exists) after updating the schedule
               (setf (dispatch-status-next-rted status) nil)))))))

    ;; Step 2 - getting the next decision

    ;; always ask for a new execution decision. a new contingent event may have come in
    (let ((last-rted (dispatch-status-next-rted status))
          (next-rted (sched:get-next-rted scheduler elapsed-time)))

      ;; there's a better RTED
      (when (and (not (null next-rted))
                 (< (sched:rted-time next-rted)
                    (if (not (null last-rted)) (sched:rted-time last-rted) +double-inf+)))
        (setf (dispatch-status-next-rted status) next-rted)
        (when (not (null last-rted))
          (print-when-verbose dispatcher "Last RTED: ~{~a~^, ~} at ~d~%"
                              (map 'list #'(lambda (event-noop) (first event-noop))
                                   (sched:rted-events last-rted))
                              (sched:rted-time last-rted)))
        (print-when-verbose dispatcher "Next RTED: ~{~a~^, ~} at ~d~%"
                            (map 'list #'(lambda (event-noop) (first event-noop))
                                 (sched:rted-events next-rted))
                            (sched:rted-time next-rted))))

    (when (not (null (dispatch-status-next-rted status)))
      (setf event-noops-to-dispatch (sched:rted-events (dispatch-status-next-rted status)))
      (setf time-to-dispatch (sched:rted-time (dispatch-status-next-rted status))))

    ;; filter any events that have already been dispatched
    (setf event-noops-to-dispatch
          (loop :for (event-id noop) :in event-noops-to-dispatch
                :when (null (gethash event-id (history-of dispatcher)))
                  :collecting (list event-id noop)
                :else :do (print-when-verbose dispatcher "Already dispatched ~A~%" event-id)))

    ;; merge the RTED and buffered events if necessary
    (when (not (null (gethash (round elapsed-time) buffered-events)))
      (print-when-verbose dispatcher "Found buffered event(s): ~{~a~^, ~}~%"
                          (gethash (round elapsed-time) buffered-events))
      (setf event-noops-to-dispatch
            (append event-noops-to-dispatch (gethash (round elapsed-time) buffered-events)))

      ;; guarantee that we have a time to dispatch. this won't be set if there isn't an RTED
      ;; TODO not quite right. only set if there actually are buffered events to dispatch
      ;; TODO pop the buffered event when successfully scheduled?
      (setf time-to-dispatch elapsed-time))

    ;; no need to continue if there aren't events to possibly dispatch
    (when (zerop (length event-noops-to-dispatch))
      (print-when-verbose dispatcher "No events to dispatch~%")
      (return-from tick t))

    (when (> (- time-to-dispatch elapsed-time) (epsilon-of dispatcher))
      ;; it's too early to dispatch the next decision, so run this loop again and hopefully enough
      ;; time passes
      (return-from tick t))

    ;; we need to make sure we always execute normalized lower bounds before their contingent end
    ;; points (Hunsberger 2016 p.142). luckily we can just sort event-noops alphabetically because
    ;; `(string-lessp "++LOWER-foo-REWOL++" "foo")' is always `t'.
    (setf event-noops-to-dispatch (sort event-noops-to-dispatch
                                        #'(lambda (event-noop1 event-noop2)
                                            (string-lessp (first event-noop1) (first event-noop2)))))

    ;;; Step 3 - initiating execution
    (print-when-verbose dispatcher "Dispatching ~{~a~^, ~}~%" event-noops-to-dispatch)

    ;; separate events that actually need to be executed vs noops
    (let* (real-events
           noop-events)
      (loop :for (event-id noop) :in event-noops-to-dispatch
            :if noop
              :do (setf noop-events (append noop-events (list event-id)))
            :else
              :do (setf real-events (append real-events (list event-id))))

      ;; 3.a) Update the schedule with the noop events at the exact event time
      (loop :for event-id :in noop-events
            :do (progn (update-schedule! dispatcher event-id elapsed-time)
                       ;; invalidate next decision (if one exists) after updating the schedule
                       (setf (dispatch-status-next-rted status) nil)))

      ;; 3.b) Send the real events to the driver
      (if (not (null driver))
          (execute-now! driver (make-instance 'batch-dispatch-events :events real-events))
          (loop :for event-id :in real-events
                :do (progn (update-schedule! dispatcher event-id elapsed-time)
                           ;; invalidate next decision (if one exists) after updating the schedule
                           (setf (dispatch-status-next-rted status) nil))))

      ;; track event noops dispatched for broadcasting purposes
      (loop :for event-noop :in event-noops-to-dispatch :do
        (setf (gethash event-noop (dispatched-event-noops-of dispatcher)) nil))

      ;; track when events were dispatched
      ;; (mapc (lambda (e) (setf (gethash e (history-of dispatcher)) elapsed-time))
      ;;       (nconc real-events noop-events))

      ;; events were definitely dispatched. return t to indicate we can continue
      t)))

(defmethod print-when-verbose ((dispatcher dynamic-dispatcher) &rest message)
  "Print something if the user wants a lot of timestamped debug info"
  (when (and (verbosep dispatcher)
             (not (equal (last-message dispatcher) message)))
    (let* ((clock (clock-of dispatcher))
           (start-stamp (start-timestamp-of dispatcher))
           (elapsed-time (time:timestamp-difference (exec:clock-timestamp clock)
                                                    start-stamp)))
      (with-slots (output-command) dispatcher
        (apply output-command (list t "DISP: t=~d: " (round elapsed-time)))
        (apply output-command (cons t message))
        (setf (last-message dispatcher) message)))))
