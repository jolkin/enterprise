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
;;;     Initializing Propagation
;;;
;;; ***********************************************************************

;;;void
;;;Initialize()
;;;
;;; // Set shortest path length for all s but start to infinity.
;;;
;;; // Q - a LIFO Queue
;;; // d(s) - length of shortest path found from sstart to s.
;;; // p(s) - next to last vertex on shortest path from sstart to s.
;;; // v(s) - vertex has been previously visited (relaxed).
;;;
;;;{01} Q := {};
;;;{02} for all s in V(G)
;;;{03}   d(s) := infinity;
;;;{04}   p(s) := unknown;
;;;{04a}  v(s) := false;
;;;{new}  s(s) := unreached;
;;;{05} d(sstart) := 0;
;;;{05a} v(sstart) := false;
;;;{new} s(sstart) := labeled;
;;;{06} Q.insert(sstart);

;;; Reviewed by BCW.
(defmethod initialize! ((STN itc-stn))
  "Initialize upper and lower bounds of event times for simple
   temporal network STN, and all propagation information.

   Leaves inserted/removed status of constraints unchanged."

  ;; Initialize STN properties that support consistency checking and propagation,
  ;; except those local to events and constraints.
  (STN-wide-initialize! stn)

  ;; Initialize the lower and upper bound values and
  ;; support of all events in STN.
  (dolist (e (STN-events STN))
    (event-initialize! e))

  ;; Initialize the consequences and in-conflict? flags
  ;; of all constraints.
  (dolist (c (constraint-system-constraints STN))
    (STC-initialize! c))

  (let ((ub-queue (STN-ub-queue STN))
        (lb-queue (STN-lb-queue STN))
        (start (STN-start STN)))


    ;; Initialize the upper and lower bound values and support
    ;; of the START event of STN.
    (start-initialize! start)
    ;; Re-initialize the upper and lower bound propagation queues.
    ;; The first time that upper and lower bounds and consistency
    ;; are computed, propagation emanates from the START event of
    ;; STN.
    (queue-insert! start ub-queue)
    (queue-insert! start lb-queue)

    T))

;;;   *** Support for Initializing a Simple Temporal Network

(defgeneric STN-wide-initialize! (stn)
  (:documentation
   "Let STN be a simple temporal network that supports incremental
    temporal consistency.

    Initialize properties of STN that are constraint-system-wide,
    and support propagation.  Doesn't change or initialize
    the events or constraints contained in STN.

    Note: To check consistency of the STN the first time,
          it is sufficient to propagate from the start of the STN alone."))

;;; Reviewed by BCW.
(defmethod STN-wide-initialize! ((stn itc-stn))

  "Let STN be a simple temporal network that supports incremental
   temporal consistency.

   Initialize properties of STN that are constraint-system-wide,
   and support propagation.  Doesn't change or initialize
   the events or constraints contained in STN.

   Note: To check consistency of the STN the first time,
         it is sufficient to propagate from the start of the STN alone."

  ;; Clears the three queues used for checking STN consistency
  ;; and bounds:  a) the queue of event pairs whose edges have changed,
  ;; b) the queue of upper bounds to be propagated, and c) the queue
  ;; of lower bounds to be propagated.
  (clear-event-pair-queue! stn)
  (clear-queue! (stn-lb-queue stn))
  (clear-queue! (stn-ub-queue stn))

  ;; Record that consistency has not yet been checked.
  ;; Clear related slots (inconsistent? and conflicts).
  (itc-stn-lb-not-propagated! stn)
  (itc-stn-ub-consistency-not-checked! stn)

  T)


;;; Reviewed by BCW.
(defgeneric clear-event-pair-queue! (STN)
  (:documentation
   "Let STN be a simple temporal network that supports
    incremental temporal consistency checking.

   Removes all event pairs from STN's event-pair queue."))

(defmethod clear-event-pair-queue! ((STN itc-stn))

  "Let STN be a simple temporal network that supports
   incremental temporal consistency checking.

   Removes all event pairs from STN's event-pair queue."

  (loop with q = (stn-event-pair-queue STN)

      while (has-event-pairs-queued? stn)

      for event-pair = (queue-pop q)
      do (event-pair-dequeued! event-pair)))


;;;   *** Initializing a Start Event

;;;{05} d(sstart) := 0;
;;;{05a} v(sstart) := false;
;;;{new} s(sstart) := labeled;
;;;NEW: Each node now has a status of {unreached, labeled, scanned}.
;;;     It is a variation of label correcting operation.
;;;     The start event will be given "labeled" status when initialized

;;; Reviewed by BCW.
(defmethod start-initialize! ((event itc-event))

  "Let EVENT be the start event of its simple temporal network.

   Initialize testing of consistency and bound computation
   for start EVENT."

  ;; Initialize lower bound propagation.
  (start-lb-initialize! event)

  ;; Initialize upper bound propagation.
  (start-ub-initialize! event)

  ;; Initialize event's status
  ;; (+labeled+, +scanned+, or +unreached+).
  (start-status-initialize! event)

  T)

;;;{05} d(sstart) := 0;

(defgeneric start-lb-initialize! (start)
  (:documentation
   "Initialize testing of consistency and lower bound
    computation for start EVENT."))

(defmethod start-lb-initialize! ((start itc-event))

  "Initialize testing of consistency and lower bound
   computation for start EVENT."

  (setf (event-lb start) 0)
  (clear-event-lb-support! start)
  (event-lb-visited! start)
  T)

(defgeneric start-ub-initialize! (start)
  (:documentation
   "Initialize testing of consistency and upper bound
    computation for start EVENT."))

;;;{05a} v(sstart) := false;

;;; Check:
;;;   o Check all callers to see if
;;;;   (start-status-initialize! event) should be called as well.
(defmethod start-ub-initialize! ((start itc-event))

  "Initialize testing of consistency and upper bound
   computation for start EVENT."

  (setf (event-ub start) 0)
  (clear-event-ub-support! start)
  (event-ub-visited! start)
  T)

(defgeneric start-status-initialize! (start)
  (:documentation
   "Initialize testing of consistency and upper bound
    computation for start EVENT."))

;;;{new} s(sstart) := labeled;
;;;NEW: Each node now has a status of {unreached, labeled, scanned}.
;;;     It is a variation of label correcting operation.
;;;     The start event will be given "labeled" status when initialized

;;; Check:
;;; o Do we maintain a status only for UB propagation, or LB as well?
(defmethod start-status-initialize! ((start itc-event))

  "Initialize testing of consistency and upper bound
   computation for start EVENT."

  (setf (event-status start) +labeled+)
  T)


;;;   *** Initializing an Event ***

;;;{03}   d(s) := infinity;
;;;{04}   p(s) := unknown;
;;;{04a}  v(s) := false;
;;;{new}  s(s) := unreached;
;;;NEW: Each node now has a status of {unreached, labeled, scanned}.
;;;     It is a variation of label correcting operation.
;;;     The other events will be given "unreached" status when initialized
(defmethod event-initialize! ((event itc-event))

  "Initialize testing of consistency and bound computation
   for non-start EVENT."

  (event-lb-initialize! event)
  (event-ub-initialize! event)
  (event-status-initialize! event)
  T)

(defgeneric event-lb-initialize! (event)
  (:documentation
   "Initialize testing of consistency and lower bound
    computation for non-start EVENT."))

;;;{03'}   d(s) := -infinity;
;;;{04'}   p(s) := unknown;
;;;{04a'}  v(s) := false;
;;;{new}  s(s) := unreached;
(defmethod event-lb-initialize! ((event itc-event))

  "Initialize testing of consistency and lower bound
   computation for non-start EVENT."

  (setf (event-lb event)
    +-infinity+)
  (clear-event-lb-support! event)
  (event-not-lb-visited! event)
  T)

(defgeneric event-ub-initialize! (event)
  (:documentation
   "Initialize testing of consistency and upper bound
    computation for non-start EVENT."))

;;;{03}   d(s) := infinity;
;;;{04}   p(s) := unknown;
;;;{04a}  v(s) := false;
;;;{new}  s(s) := unreached;
(defmethod event-ub-initialize! ((event itc-event))

  "Initialize testing of consistency and upper bound
   computation for non-start EVENT."

  (setf (event-ub event)
    +infinity+)
  (clear-event-ub-support! event)
  (event-not-ub-visited! event)
  T)

(defgeneric event-status-initialize! (event)
  (:documentation
   "Initialize testing of consistency and upper bound
    computation for non-start EVENT."))

;;;{03}   d(s) := infinity;
;;;{04}   p(s) := unknown;
;;;{04a}  v(s) := false;
;;;{new}  s(s) := unreached;
;;;NEW: Each node now has a status of {unreached, labeled, scanned}.
;;;     It is a variation of label correcting operation.
;;;     The other events will be given "unreached" status when initialized
(defmethod event-status-initialize! ((event itc-event))

  "Initialize testing of consistency and upper bound
   computation for non-start EVENT."

  (setf (event-status event) +unreached+)
  T)


;;;   *** Initializing a Constraint ***

(defgeneric STC-initialize! (stc)
  (:documentation
   "Initialize properties of simple temporal constraint STC,
    used for testing consistency and oomputing bounds.

    Leaves inserted/Removed status of constraint unchanged."))

(defmethod STC-initialize! ((stc itc-stc))

  "Initialize properties of simple temporal constraint STC,
   used for testing consistency and oomputing bounds.

   Leaves inserted/Removed status of constraint unchanged."

  ;; Initialize the two d-edges representing constraint.
  (dolist (edge (stc-d-edges stc))
    (d-edge-initialize! edge))
  T)


;;;   *** Initializing a Distance Edge ***

(defgeneric d-edge-initialize! (edge)
  (:documentation
   "Initialize distance EDGE's properties, used to compute
    consistency and bounds on events.
    Leaves edge inserted/removed status unchanged."))

(defmethod d-edge-initialize! ((edge itc-d-edge))

  "Initialize distance EDGE's properties, used to compute
   consistency and bounds on events.
   Leaves edge inserted/removed status unchanged."

  ;;; EDGE has no consequences
  (clear-d-edge-lb-consequent! edge)
  (clear-d-edge-ub-consequent! edge)

  ;;; and does not participate in an inconsistency.
;;;  (setf (d-edge-in-conflict? edge) nil)

  T)
