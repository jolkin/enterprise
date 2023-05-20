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
    :accessor epsilon-of))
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
         (real-dynamic-dispatcher (make-instance 'dispatcher::simulated-dispatcher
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

    ;; keep a reference to the actual dispatcher
    (setf (dispatcher-of bridge) real-dynamic-dispatcher)

    ;; kick off dispatching
    (dispatcher:run-dispatcher real-dynamic-dispatcher)))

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

(defmethod current-commitments ())

(defmethod exec:observe-event! ((executive kirk-executive) event-id)
  "Observe a (contingent) event at this moment

   Returns bool success"

  ;; HACK remove all this mapping. it's just for Cam's demo
  (let ((demo-event-mapping (make-hash-table :test #'equal))
        revised-event-id)

    ;; astro
    ;; 0: +ROVER-PUSHING::START+
    ;; 1: +WAIT-TWO::START+
    ;; 2: +HUMAN-FACETIME::START+
    ;; 3: +ROVER-DRILLING::START+
    ;; 4: +WAIT-ONE::START+
    ;; 5: +HUMAN-CLOSEOUT::START+
    ;;
    ;; rover
    ;; 0: +HUMAN-FACETIME::END+
    ;; 1: +WAIT-ONE:END+
    ;; 2: +ROVER-DRILLING::END+
    ;; 3: +HUMAN-SETUP-SCIENCE::END+
    ;; 4: +ROVER-PUSHING::END+

    ;; events the rover receives
    (setf (gethash "+WAIT-ONE::START+" demo-event-mapping) "+HUMAN-SETUP-SCIENCE::END+")
    (setf (gethash "+WAIT-TWO::START+" demo-event-mapping) "+HUMAN-FACETIME::END+")

    ;; events the astro receives
    (setf (gethash "+ROVER-DRILLING::END+" demo-event-mapping) "+HUMAN-FACETIME::START+")
    (setf (gethash "+ROVER-PUSHING::END+" demo-event-mapping) "+HUMAN-CLOSEOUT::START+")

    (multiple-value-bind (mapped-event-id mapped-event-p)
        (gethash event-id demo-event-mapping)
      (setf revised-event-id
            (if mapped-event-p
                mapped-event-id
                event-id)))

  (dispatcher:observe-event! (dispatcher-of (dispatch-bridge-of executive)) revised-event-id)))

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
