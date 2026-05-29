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
;;;                Simple Temporal Network (STN)
;;;                      Event-Space Objects
;;;
;;; ***********************************************************************

;;;   Object represents the space of all candidate schedules for an STN.
;;;   A set of event variable, where each event is a real valued variable.
;;;   One event is identified as the distinguished START-EVENT, which
;;;   precedes or co-occurs with all other events.


;;; Fix:
;;; o Write initialize-instance.

(defclass stn-event-space (cs-state-space)

  ((default-variable-type-name :initform :event)

   (events
    :accessor stn-event-space-events
    :initform '()
    :documentation "EVENTS is the list of all event objects associated with
                    STN-EVENT-SPACE, where an event is a real-value variable
                    denoting the  time when event occurs."))

  (:documentation
   "A STN event-space denotes the space of possible schedules for an STN,
    represented by assignments to event variables."))


;;;   ***
;;;   *** Variable Type Class
;;;   ***

(defmethod variable-type-class ((state-space stn-event-space)
                                (variable-type-name (eql :event)))

  "Variable class for the STN variable type named :EVENT.
   See generic function's documentation string. "

  +STN-event-variable-class+)
