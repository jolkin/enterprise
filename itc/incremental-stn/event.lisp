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

;;; To Do:
;;; o Document lb/ub-children.  It looks like they were added by
;;;   Andrew Yi Huang.

;;; Extends events to include slots for itc reasoning.
(defclass itc-event (event)

  ((lb-support
    :accessor event-lb-support
    :initform +unknown+
    :documentation
    "Support for event's lower bound.  If the bound is infinite, then nil.
     If bound is inferred, then support is a distance edge.")

   (ub-support
    :accessor event-ub-support
    :initform +unknown+
    :documentation
    "Support for event's upper bound.  If the bound is infinite, then nil.
     If bound is inferred, then support is a distance edge.")

   (lb-children
    :accessor event-lb-children
    :initform nil
    :documentation
    "Support for event's lower bound.
     If bound is inferred, then children are some distance edges.")

   (ub-children
    :accessor event-ub-children
    :initform nil
    :documentation
    "Support for event's upper bound.
     If bound is inferred, then children are some distance edges.")

   (lb-visited?
    :accessor event-lb-visited?
    :initform nil
    :documentation
    "True if event has been visited by lower-bound propagation.")

   (ub-visited?
    :accessor event-ub-visited?
    :initform nil
    :documentation
    "True if event has been visited by upper-bound propagation.")

   (status
    :accessor event-status
    :initform +unreached+
    :documentation
    "The status of the event can be of 3 types: UNREACHED, LABELED and SCANNED."))

  (:documentation
   "Event object holds information about an event variable of an ITC
   simple temporal network."))


;;;(defun print-event-name (event stream depth)
;;;
;;;  " Print EVENT's name."
;;;
;;;  (declare (ignore depth))
;;;  (format stream "~a" (ignore-errors (event-name event))))


;;;   *** Marking an Event as Visited During Propagation ***

(defmacro event-lb-visited! (event)

  "Records that EVENT has been visited by lower
   bound propagation."

  `(setf (event-lb-visited? ,event) 't))

(defmacro event-ub-visited! (event)

  "Records that EVENT has been visited by upper
   bound propagation."

  `(setf (event-ub-visited? ,event) 't))

(defmacro event-not-lb-visited! (event)

  "Records that EVENT has NOT been visited by lower
   bound propagation."

  `(setf (event-lb-visited? ,event) 'nil))

(defmacro event-not-ub-visited! (event)

  "Records that EVENT has NOT been visited by upper
   bound propagation."

  `(setf (event-ub-visited? ,event) 'nil))

(defmacro event-lb-useless? (s)

  "Returns true iff the lower bound on event S
   provides no useful constraint for further propagation."

  `(and (eql (event-lb ,s)
             ',+-infinity+)

        (eql (event-lb-support ,s)
             ',+unknown+)))

;;; Check:
;;; Why is it useful if its bound is +infinity+ but it is supported.
;;; Can this case occur?  If so, why do we allow a supported bound
;;; to be recorded as infinity?
(defmacro event-ub-useless? (s)

  "Returns true iff the upper bound on event S
   provides no useful constraint for further propagation."

  `(and (eql (event-ub ,s)
             ',+infinity+)

        (eql (event-ub-support ,s)
             ',+unknown+)))
