(in-package #:kirk-v2/executive)

(exec:define-executive-class kirk-executive (exec:simple-executive)
  ((child-executive
    :type executive
    :initarg :child-executive)
   (dynamic-p
    :initarg :dynamic-p
    :accessor dynamic-p
    :initform nil
    :documentation "If T, use a dynamic (delay) dispatcher. Else use an SC dispatcher")
   (simulate-p
    :initarg :simulate-p
    :accessor simulate-p
    :initform nil
    :documentation "If T, automatically update a simulated clock")
   (tolerance
    :initarg :tolerance
    :accessor tolerance-of
    :initform 0
    :documentation "Tolerance for the scheduler in checking assignments")
   (epsilon
    :initarg :epsilon
    :accessor epsilon-of
    :initform 0
    :documentation "Early execution time")
   (optimistic-p
    :initarg :optimistic
    :accessor is-optimistic
    :initform nil
    :documentation "If T, try to rework the STNU if contingent events arrive early")
   (peer-addresses
    :initarg :peer-addresses
    :initform ()
    :accessor peer-addresses-of
    :documentation
    "List of ip:port addresses of other Kirks to which we should be sending messages when we have
     completed free (and real) events")
   (my-address
    :initarg :my-address
    :initform nil
    :accessor address-of
    :documentation "My protocol://ip:port address if this Kirk is listening for events on a port")
   (dispatch-bridge
    :accessor dispatch-bridge-of
    :documentation "Connection to the dispatcher"))
  (:default-initargs
   :name "kirk")
  (:goal-types rmpl-control-program-goal))

(defclass dispatch-bridge ()
  ((%clock
    :initarg :clock)
   (%child-executive
    :initarg :child-executive)
   (%context
    :initarg :context)
   (%verbose
    :initarg :verbose
    :reader verbose-p)
   (%optimistic
    :initarg :optimistic
    :reader is-optimistic)
   (peer-addresses
    :initarg :peer-addresses
    :initform ()
    :accessor peer-addresses-of)
   (my-address
    :initarg :my-address
    :initform nil
    :accessor address-of)
   (ctg-event-ids
    :accessor ctg-event-ids
    :initform ()
    :documentation "Track characters to use to represent events")
   (%dispatcher
    :accessor dispatcher-of
    :documentation "The component in charge of deciding when to act")
   (tolerance
    :initarg :tolerance
    :accessor tolerance-of)
   (epsilon
    :initarg :epsilon
    :accessor epsilon-of)
   (ready
    :initform nil
    :accessor is-ready
    :documentation "Whether the dispatch bridge has completed initialization"))
  (:documentation
   "The dispatcher implemented by KIRK-V2/DISPATCHER is tied to a specific
plan. The dispatcher needed by MTK-EXECUTIVE is not. This class bridges the
gap."))

(defmethod exec:execute-plan! ((bridge dispatch-bridge) plan &key)
  (let* ((driver (make-instance 'dispatcher::mtk-executive-event-driver
                                :child-executive (slot-value bridge '%child-executive)
                                :context (slot-value bridge '%context)
                                :plan (first plan)))
         (real-dispatcher (make-instance 'dispatcher::event-dispatcher
                                         :clock (slot-value bridge '%clock)
                                         :driver driver
                                         :plan (first plan))))

    (setf (is-ready bridge) t)
    (dispatcher:run-dispatcher real-dispatcher)))

(defclass dynamic-dispatch-bridge (dispatch-bridge)
  ())

(defmethod exec:execute-plan! ((bridge dynamic-dispatch-bridge) plan &key)
  (let* ((clock (slot-value bridge '%clock))
         (mailbox (safe-queue:make-mailbox))
         (driver (make-instance 'dispatcher::mtk-executive-event-driver
                                :child-executive (slot-value bridge '%child-executive)
                                :peer-addresses (peer-addresses-of bridge)
                                :my-address (address-of bridge)
                                :context (slot-value bridge '%context)
                                :plan (first plan)
                                :clock clock
                                :mailbox mailbox))
         (real-dynamic-dispatcher (make-instance 'dispatcher::dynamic-dispatcher
                                         :driver driver
                                         :clock clock
                                         :mailbox mailbox
                                         :optimistic (is-optimistic bridge)
                                         :tolerance (tolerance-of bridge)
                                         :epsilon (epsilon-of bridge)
                                         :plan (first plan)
                                         :verbose (verbose-p bridge))))

    ;; track contingent event IDs so we can help the user monitor events
    (setf (ctg-event-ids bridge)
          (map 'list #'first (remove-if-not #'second
                                            (dispatcher:all-events real-dynamic-dispatcher))))

    (setf (dispatcher-of bridge) real-dynamic-dispatcher)
    (dispatcher:set-start-timestamp real-dynamic-dispatcher)
    (setf (is-ready bridge) t)
    (dispatcher:run-dispatcher real-dynamic-dispatcher)))

(defclass simulated-dispatch-bridge (dispatch-bridge)
  ()
  (:documentation
   "Same as the dynamic-dispatcher, but with a clock that is automatically updated"))

(defmethod exec:execute-plan! ((bridge simulated-dispatch-bridge) plan &key)
  (let* ((clock (slot-value bridge '%clock))
         (mailbox (safe-queue:make-mailbox))
         (driver (make-instance 'dispatcher::mtk-executive-event-driver
                                :child-executive (slot-value bridge '%child-executive)
                                :context (slot-value bridge '%context)
                                :plan (first plan)
                                :clock clock
                                :mailbox mailbox))
         (simulated-dynamic-dispatcher (make-instance 'dispatcher::simulated-dispatcher
                                                 :driver driver
                                                 :clock clock
                                                 :mailbox mailbox
                                                 :optimistic (is-optimistic bridge)
                                                 :tolerance (tolerance-of bridge)
                                                 :epsilon (epsilon-of bridge)
                                                 :plan (first plan)
                                                 :verbose (verbose-p bridge))))

    ;; track contingent event IDs so we can help the user monitor events
    (setf (ctg-event-ids bridge)
          (map 'list #'first (remove-if-not #'second
                                            (dispatcher:all-events simulated-dynamic-dispatcher))))

    ;; keep a reference to the actual dispatcher
    (setf (dispatcher-of bridge) simulated-dynamic-dispatcher)
    (dispatcher:set-start-timestamp simulated-dynamic-dispatcher)
    (setf (is-ready bridge) t)
    ;; kick off dispatching
    (dispatcher:run-dispatcher simulated-dynamic-dispatcher)))

(defmethod exec:simple-executive-make-planner ((executive kirk-executive) context &key)
  (planner::make-planner (exec:goal-of context)))

(defmethod exec:simple-executive-planner-next-plans ((planner planner::planner) &key)
  (planner::next-plans planner))

(defmethod exec:simple-executive-make-dispatcher ((executive kirk-executive) context)
  (let ((bridge (make-instance (cond ((and (dynamic-p executive)
                                           (not (simulate-p executive)))
                                      'dynamic-dispatch-bridge)
                                     ((simulate-p executive)
                                      'simulated-dispatch-bridge)
                                     (t
                                      'dispatch-bridge))
                               :clock (exec:clock-of executive)
                               :child-executive (slot-value executive 'child-executive)
                               :context context
                               :optimistic (is-optimistic executive)
                               :tolerance (tolerance-of executive)
                               :epsilon (epsilon-of executive)
                               :peer-addresses (peer-addresses-of executive)
                               :my-address (address-of executive)
                               :verbose (slot-value executive 'mtk-executive::verbose))))

    (setf (dispatch-bridge-of executive) bridge)
    bridge))

(defmethod waiting-for-ctg? ((executive kirk-executive))
  "Get contingent events that are enabled

   Returns:
    (list (values event-name (list lower-bound upper-bound)))"
  (dispatcher:waiting? (dispatcher-of (dispatch-bridge-of executive))))

(defmethod list-ctg-events ((executive kirk-executive))
  "Get the contingent events that need to be monitored. Includes executed and unexecuted events.
   Events are not guaranteed to be listed in ascending temporal order.

   Returns a list of strings"
  (ctg-event-ids (dispatch-bridge-of executive)))

(defmethod ready-p ((executive kirk-executive))
  "Whether the executive has completed the necessary steps to initialize and execute"
  (is-ready (dispatch-bridge-of executive)))

(defmethod current-commitments ())

(defmethod exec:observe-event! ((executive kirk-executive) event-id)
  "Observe a (contingent) event at this moment

   Returns bool success"

  (dispatcher:observe-event! (dispatcher-of (dispatch-bridge-of executive)) event-id))

(defmethod history-of ((executive kirk-executive))
  (dispatcher::history-of (dispatcher-of (dispatch-bridge-of executive))))

(defmethod history-list-of ((executive kirk-executive))
  "Convenience method to get the history of executed events in a format that can be passed to `cl-ansi-term'
   Returns: (list (list event-name time))"
  (let ((history (history-of executive))
        (result (list '("What" "When (s)"))))
    (alexandria:maphash-keys #'(lambda (key)
                                 (setf result
                                       (append result
                                               (list (list key (round (gethash key history))))))) history)
    ;; TODO wouldn't be a bad idea to sort this in ascending order
    result))

(defmethod start-timestamp-of ((executive kirk-executive))
  "Get time clock time of the dispatcher when it started"
  (dispatcher::start-timestamp-of (dispatcher-of (dispatch-bridge-of executive))))
