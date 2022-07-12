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

(defclass itc-stn-event-space (conditional-state-space stn-event-space)
  ()
  (:documentation
   "A STN event-space denotes the space of possible schedules for an STN,
    represented by assignments to event variables."))


;;;   ***
;;;   *** Variable Type Class
;;;   ***

(defmethod variable-type-class ((state-space itc-stn-event-space)
                                (variable-type-name (eql :event)))

  "Variable class for the STN variable type named :EVENT.
   See generic function's documentation string. "

  +ITC-STN-event-variable-class+)
