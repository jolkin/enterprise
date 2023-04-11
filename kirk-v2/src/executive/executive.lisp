(in-package #:kirk-v2/executive)

;; (defsection @kirk-v2/executive (:title "Kirk Executive")
;;   "This section provides an implementation of the Kirk executive. This
;;   executive ties together Kirk's planning and dispatching capabilities and
;;   exposes them via the @KIRK-V2/EXECUTIVE-API."
;;   (kirk-executive class))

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
   (%dispatcher
    :accessor dispatcher-of
    :documentation "The component in charge of deciding when to act"))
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

    (dispatcher::run-dispatcher real-dispatcher)))

(defclass dynamic-dispatch-bridge (dispatch-bridge)
  ())

(defmethod exec:execute-plan! ((bridge dynamic-dispatch-bridge) plan &key)
  (let* ((clock (slot-value bridge '%clock))
         (mailbox (safe-queue:make-mailbox))
         (driver (make-instance 'dispatcher::mtk-executive-event-driver
                                :child-executive (slot-value bridge '%child-executive)
                                :context (slot-value bridge '%context)
                                :plan (first plan)
                                :clock clock
                                :mailbox mailbox))
         (real-dispatcher (make-instance 'dispatcher::dynamic-dispatcher
                                         :driver driver
                                         :clock clock
                                         :mailbox mailbox
                                         :plan (first plan)
                                         :verbose (verbose-p bridge))))

    (setf (dispatcher-of bridge) real-dispatcher)
    (dispatcher::run-dispatcher real-dispatcher)))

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
                                                 :plan (first plan)
                                                 :verbose (verbose-p bridge))))

    (setf (dispatcher-of bridge) real-dynamic-dispatcher)
    (dispatcher::run-dispatcher real-dynamic-dispatcher)))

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
                               :verbose (slot-value executive 'mtk-executive::verbose))))

    (setf (dispatch-bridge-of executive) bridge)
    bridge))

(defmethod waiting-for-ctg? ((executive kirk-executive))
  "Get contingent events that are enabled

   Returns:
    (list (values event-name (list lower-bound upper-bound)))"
  (dispatcher:waiting? (dispatcher-of (dispatch-bridge-of executive))))

(defmethod exec:observe-event! ((executive kirk-executive) event-id)
  "Observe a contingent event")
