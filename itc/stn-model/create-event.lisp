;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-15 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)

;;;   *** Creating Events

(defgeneric get-event (event-name network)
  (:documentation
   "Returns the event object of NETWORK described
    by EVENT-NAME.  If the object already exists,
    it is returned; otherwise, a new event object
    is created, associated with NETWORK and returned.

    Note: This is the preferred way to create a new
    event since it avoids duplication."))

;;; Fix:
;;; o New-variable isn't setting up state-space for variable.  Causes Test1 to fail.
(defmethod get-event
    (event-name (network STN))

  "Returns the event object of NETWORK described
   by EVENT-NAME.  If the object already exists,
   it is returned; otherwise, a new event object
   is created, associated with NETWORK and returned.

   Note: This is the preferred way to create a new
   event since it avoids duplication."

  (or (find-event event-name network)
      (progn

        (debug-print-for :itc t "New event ~a"
                         event-name)

        (new-variable (cs-state-space network)
                      :name event-name
                      :type :event
                      :source network
                      :start? nil))))

;; NOTE: The following is before   )))
;; Fix Delete when tests pass.
;; (make-instance 'event :name event-name
;;                :network network
;;                :start? nil)
