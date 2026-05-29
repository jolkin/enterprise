;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-2010 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)

;;;   *** Events

;; Fix Delete when tests pass.
;; (defmethod get-event
;;     (event-name (network ITC-STN))

;;   " Returns the event object of NETWORK described
;;     by EVENT-NAME.  If the object already exists,
;;     it is returned; otherwise, a new event object
;;     is created, associated with NETWORK and returned.

;;     Note: This is the preferred way to create a new
;;     event since it avoids duplication."

;;   (or (find-event event-name network)
;;    (make-instance 'itc-event :name event-name
;;                   :network network
;;                   :start? nil)))
