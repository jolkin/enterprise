;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)


;;; ***********************************************************************
;;;
;;;                Simple Temporal Network (STN) Objects
;;;
;;; ***********************************************************************

;;;   Object holds all information about a simple temporal network STN.
;;;   An STN is a set of EVENTS and a set of simple temporal constraints
;;;   STCs on events.  Each event is a real valued variable.  A simple
;;;   temporal constraint on events A, B is specified by interval [lb,ub],
;;;   and is satisfied iff (A - B) in [lb,ub].

;;; FIX BCW: checked - Do we want to require all STN solvers to be relaxable? -> For ITC-STN, yes.
;;;          - This may or may not be a steep requirement on temporal solvers.
;;;    - Action Item for Peng Yu to address.

(defclass STN (relaxable-constraint-system
               essential-state-constraint-system)

  ((name :initform (gentemp "STN-"))

   (state-space-type :initform +stn-event-space-class+)

   (default-constraint-type-name :initform :simple-temporal
     :Documentation
     "Sets the default constraint class for STN to be :simple-temporal.
                                    The default is the class type used to instantiate constraint specifications
                                    when a type keyword is not specified, using :type.  The mapping from user type
                                    names to their corresponding class type is specified by specializing method
                                    constraint-type-class.")

   ;;Added by Peng;
   (start-event-name
    :initarg :start-event-name
    :initform nil)

   (start
    :accessor STN-start
    :initform nil
    :documentation
    "START is a distinguished event of STN, denoting the beginning of time.
    Every event must be constrained so that it does not appear before START.")

   ;; Fix Delete when tests pass.
   ;; (events
   ;;  :accessor STN-events
   ;;  :initform '()
   ;;  :documentation "EVENTS is the list of all event objects associated with
   ;;                 STN, where an event is a real-value variable denoting the
   ;;                 time when event occurs.")
   ;; (event-ht
   ;;  :accessor STN-event-ht
   ;;  :initform (make-hash-table :test #'equal)
   ;;  :documentation
   ;;  "EVENT-HT holds the hash table that maps EVENT names to event objects.
   ;;   This is used when simple temporal constraints are created, to map
   ;;   quickly from event names to their corresponding object.")

   (event-pair-ht
    :accessor STN-event-pair-ht
    :initform (make-hash-table :test #'equal)
    :documentation
    "EVENT-PAIR-HT holds a hash table that maps pairs of event names to event
     pair objects, from the first to the second edge.  Each event pair object
     includes all edges between those events, sorted by increasing order of
     upper bound."))

  (:documentation "NAME is a lisp object denoting the STN's name."))

;;;
;;;   Declaring Variable Types
;;;

;;; Adds :SIMPLE-TEMPORAL as an accepted :type in constraint-description.
(defmethod constraint-type-class ((constraint-system STN)
                                  (constraint-type-name (eql :simple-temporal)))

  "Constraint class for the constraint type named :SIMPLE-TEMPORAL.
   See generic function's documentation string. "
  +stn-model-constraint-class+)

;;;
;;;   Additional Accessors
;;;

(defmacro stn-events (stn)
  `(stn-event-space-events (cs-state-space ,stn)))

(defmacro find-event
    (event-name network)

  " Looks up and returns the event object associated
    with EVENT-NAME.  If the event object
    does not exist, it returns NIL."

  `(get-variable (cs-state-space ,network) ,event-name :check? nil))
;; Fix Delete when tests pass.
;; `(gethash ,event-name
;;          (stn-event-ht ,network))


;;;
;;;   Instantiating
;;;

;;; FIX:
;;; o The following initialize-instance, over-rides Lisp's shadowing mechanisms,
;;;   and could lead to highly unpredictable behavior.  This needs to be reimplemented.
;;;   - The line (when (string= "STN" (class-name (class-of STN)))
;;;     appears to make it so that this :after :init works only for
;;;     STN, NOT its subclasses.
;;;  - Action item for Peng Yu.

(defmethod initialize-instance :after
    ((STN STN)
     &key (START-NAME 'START) &allow-other-keys)

  "Creates a new simple temporal network named NAME.
   The network is empty, that is, it has no constraints or events
   associated with it, other than the START event.

   The function has the side effect of setting
   *DEFAULT-STN* to be the newly created network."

  ;; Makes sure this method is only called for instances of precisely this class,
  ;; not subclasses of STN.
  ;; Some modification were made by Peng Yu.

  ;;   Provide two conditional processes for STN,
  ;;   with and without specified start-event-name slot.
  ;;   Previous tests without start-event-name slot value
  ;;   will use start-name directly.

  (let ((state-space (cs-state-space stn)))
    ;; (format "~2% *** STN state space = ~a" state-space)
    ;; (break)
    (when (string= "STN" (class-name (class-of stn)))

      ;;Added by Peng

      ;; Create a start event for STN.

      ;; The START-EVENT name specified in the START-EVENT-NAME slot of STN
      ;; takes preference over the name supplied by the :START-NAME keyword
      ;; supplied by a call to make-instance.

      ;; No name is specified in the START-EVENT-NAME slot of STN,
      ;; use the name specified by make-instance keyword :START-NAME.
      (when (eql (slot-value STN 'start-event-name) nil)
        (with-slots (name) stn

          (let ((start (new-variable state-space
                                     :name START-NAME
                                     :type :event
                                     :start? T)))
            ;; NOTE: The following is before  ))
            ;;; Fix Delete when tests pass.
            ;; (make-instance 'event :name START-NAME
            ;;                :network stn
            ;;                :start? T)

            ;; Associates a start event with STN.
            (setf (STN-start STN) start)

            ;; and make STN the default.
            (setq *default-stn* stn))))

      ;; If a name is specified in the START-EVENT-NAME slot of STN,
      ;; then use it, and ignore the name specified by make-instance keyword :START-NAME.
      (when (not (eql (slot-value STN 'START-EVENT-NAME) nil)) ; Added by Peng;
        (with-slots (name) STN
          (let ((start
                 (new-variable state-space
                               :name (slot-value STN 'START-EVENT-NAME)
                               :type :event
                               :start? T)))
            ;; NOTE: The following is before   ))
             ;; Fix Delete when tests pass.
                  ;; (make-instance 'event
                  ;;                :name (slot-value STN 'START-EVENT-NAME)
                  ;;              :network stn
                  ;;              :start? T)

            ;; Associates a start event with STN
            (setf (STN-start STN) start)

            ;; and make STN the default.
            (setq *default-stn* stn))))))
   ;;End: Additions by Peng
  'T)
