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
;;;                EVENT Objects
;;;
;;; ***********************************************************************

;;; Fix:
;;; o lb/ub are useful for all numbers.  Generalize to an essential-number class.
(defclass event (cs-essential-variable)
  (
   ;; Fix Delete when tests pass.
   ;; (name
   ;;  :initarg :name
   ;;  :accessor event-name
   ;;  :initform nil
   ;;  :documentation
   ;;  "NAME is any lisp object or expression that names event.  A simple temporal
   ;;   network may have at most one event with a given NAME.")

   ;; (network
   ;;  :initarg :network
   ;;  :accessor event-network
   ;;  :initform nil
   ;;  :documentation
   ;;  "The simple temporal network that EVENT is part of.")

   (successors
    :accessor event-successors
    :initform '()
    :documentation
    "Successor distance edges in the distance graph of the simple temporal
     network.")

   (predecessors
    :accessor event-predecessors
    :initform '()
    :documentation
    "Predecessor distance edges in the distance graph of the simple temporal
     network.")

   (lb
    :accessor event-lb
    :initform +-infinity+
    :documentation
    "The tightest lower bound on EVENT, implied by the inserted constraints.")

   (ub
    :accessor event-ub
    :initform +infinity+
    :documentation
    "The tightest upper bound on EVENT, implied by the inserted constraints."))

  (:documentation
   "An event is a real-valued point in time.
    The EVENT object holds information about an event variable."))

(defmacro event-name (event)
  `(cs-variable-name ,event))

(defmacro event-state-space (event)
  `(cs-variable-state-space ,event))

(defmacro event-network (event)
  `(cs-variable-constraint-system ,event))

(defmethod initialize-instance :after
    ((event event) &key (start? nil) &allow-other-keys)

  "Creates a new temporal event.
   Event is the start event of the network IFF start? is non-nil."

  (let ((state-space (event-state-space event)))

    (cond (start?

           (debug-print-for :itc t "New Start ~a," event)
           (start-initialize! event))

          (:otherwise

           (debug-print-for :itc t "New event ~a," event)

           ;; Initialize as a non-start event.
           (event-initialize! event)))

    ;; Add events to state-space.
    (push event (stn-event-space-events state-space)))
  ;; NOTE: the following is before  )
    ;; Fix Delete when tests pass.
    ;; insert event into network's hash table,
    ;; (setf (find-event name network)
    ;;       event)

  'T)

(defmethod print-object ((obj event) stream)

  (with-slots (name) obj
    (format stream "~a" name)))


;;;   *** Initializing a Start Event

(defgeneric start-initialize! (event)
  (:documentation
   "=> Called for effect.
    Initialize testing of consistency and bound computation
    for start EVENT."))

(defmethod start-initialize! ((event event))

  "=> Called for effect.
   Initialize testing of consistency and bound computation
   for start EVENT."
  T)


;;;   *** Initializing an Event ***

(defgeneric event-initialize! (event)
  (:documentation
   "=> Called for effect.
   Initialize testing of consistency and bound computation
   for non-start EVENT."))

(defmethod event-initialize! ((event event))

  "=> Called for effect.
   Initialize testing of consistency and bound computation
   for non-start EVENT."
  T)


;;;   *** Remove an Event ***

;;; Note: Remove-event is not used.
;; (defgeneric remove-event! (event)
;;   (:documentation
;;    "=> Called for effect.
;;     Removes EVENT from the list of events
;;     of EVENT's Network."))

;; (defmethod remove-event! ((event event))
;;   "=> Called for effect.
;;     Removes EVENT from the list of events
;;     of EVENT's Network."
;;   (debug-print-for :itc t "Removing event ~a" ;; from ~A."
;;                 event)

;;   (with-slots (network) event
;;  (with-slots (events event-ht event-pair-ht) network
;;    (loop for second-event in events
;;          do (remhash (list event second-event) event-pair-ht)
;;          do (remhash (list second-event event) event-pair-ht))
;;    (setf events (remove event events)) ;remove it from the event list
;;    (remhash (event-name event) event-ht))))
