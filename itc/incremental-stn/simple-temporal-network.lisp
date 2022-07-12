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
;;;                ITC Simple Temporal Network (STN) Objects
;;;
;;; ***********************************************************************

;;;   Object holds all information about a simple temporal network STN,
;;;   AND for performing incremental inference on STNS.
;;;   An STN is a set of EVENTS and a set of simple temporal constraints
;;;   STCs on events.  Each event is a real valued variable.  A simple
;;;   temporal constraint on events A, B is specified by interval [lb,ub],
;;;   and is satisfied iff (A - B) in [lb,ub].
;;;   The ITC-STN is an extension of STN that includes slots for ITC reasoning.
(defclass ITC-STN (conditional-constraint-system STN)

  ((state-space-type :initform +itc-stn-event-space-class+)
   (default-constraint-type-name :initform :simple-temporal)

   (event-pair-queue
    :accessor STN-event-pair-queue
    :initform (make-instance 'queue)
    :documentation "Queue of event pairs, such that at least one edge in each
                    event pair has changed.")

   (lb-queue
    :accessor STN-lb-queue
    :initform (make-instance 'queue)
    :documentation
    "Queue of events whose lowerbound values are to be propagated to
     predecessors.")

   (lb-propagated?
    :accessor STN-lb-propagated?
    :initform nil
    :documentation
    "True if lowerbound consistency has been checked for STN at least once,
     since network was last initialized.")

   (ub-queue
    :accessor STN-ub-queue
    :initform (make-instance 'queue)
    :documentation "Queue of events whose upperbound values are to be
                    propagated to successors.")

   (ub-consistency-checked?
    :accessor STN-ub-consistency-checked?
    :initform nil
    :documentation
    "True if upperbound consistency has been checked for STN at least once,
     since network was last initialized.")

   (ub-inconsistent?
    :accessor STN-ub-inconsistent?
    :initform nil
    :documentation
    "True if ub-consistency has been checked, and proven inconsistent.")

   (ub-conflict
    :accessor STN-ub-conflict
    :initform '()
    :documentation "If ub-inconsistent? is True then conflict is a list
                    of d-edges that are inconsistent and nil, otherwise."))

  (:documentation "An STN object for which incremental inference can be performed.
                   NAME is a lisp object denoting the STN's name."))


;;; Adds :SIMPLE-TEMPORAL as an accepted :type in constraint-descriptiion.
(defmethod constraint-type-class ((constraint-system ITC-STN)
                                  (constraint-type-name (eql :simple-temporal)))

  "Constraint class for the constraint type named :SIMPLE-TEMPORAL.
   See generic function's documentation string. "

  'ITC-STC)

;;; Fix: - Peng Yu action item.
;;; o checked - This should be a constant, not a variable. But in constants.lisp
(defconstant default-start-event-name 'start)

;;; FIX:
;;; o Clean up this code. - Peng Yu's action item.
;;;   - checked - The two when's should make the If Then Else more clear.
;;;     (if condition (progn . then-expressions)(progn .else-expressions)) or
;;;     (cond (condition . then-expressions)(:otherwise .else-expressions))
;;;   - checked - Lots of duplication introduces lots of chances for bugs,
;;;     and makes it hard to modify the code.
;;;      - eliminate duplication between then-expresions and else-expressions.
;;;      - eliminate duplication with initialize-instance with STN.
(defmethod initialize-instance :after
    ((STN ITC-STN)
     &key (start-name default-start-event-name) &allow-other-keys)

  "Creates a new simple temporal network named NAME.
   The network is empty, that is, it has no constraints or events
   associated with it, other than the START event.

   The function has the side effect of setting
   *DEFAULT-STN* to be the newly created network."
  ;; Some modification has made by Peng to handle different start names in TPN.
  ;; Works on the same principle as modification in stn-defs.lisp.
  ;; It provides two conditional processes for ITC-STN with and without specified start-event-name slot.
  ;; Previous tests without start-event-name slot value will use start-name directly.

  (let ((state-space (cs-state-space stn))
        (start nil))

    ;; Added by Peng;
    ;; Make sure that the start event is given a valid name.
    (if (not (eql (slot-value STN 'start-event-name) nil))
        (setf start (new-variable state-space
                                  :name (slot-value stn 'start-event-name)
                                  :type :event
                                  :start? T))
        (setf start (new-variable state-space
                                  :name start-name
                                  :type :event
                                  :start? T)))

    ;; Associates a start event with STN
    (setf (STN-start STN) start)

    ;; Initializes the STN consistency algorithm.
    (STN-wide-initialize! stn)

    (queue-insert! start (stn-ub-queue stn))
    (queue-insert! start (stn-lb-queue stn))

    (setq *default-stn* stn))
  'T)


;;;   *** STN Record of Previous Propagation ***

(defmacro ITC-STN-lb-propagated! (ITC-STN)

  "Assert that lowerbound propagation has been preformed
   for simple temporal network ITC-STN at least once since
   network was last initialized."

  `(setf (STN-lb-propagated? ,ITC-STN) 't))

(defun ITC-STN-lb-not-propagated! (ITC-STN)

  "Asserts that lowerbound consistency has not been checked
   for simple temporal network ITC-STN since network was last initialized."

  (setf (STN-lb-propagated? ITC-STN) nil))

(defmacro STN-ub-consistency-checked! (ITC-STN)

  "Asserts that upperbound consistency has been checked
   for simple temporal network ITC-STN at least once since
   network was last initialized."

  `(setf (STN-ub-consistency-checked? ,ITC-STN) 't))

(defgeneric ITC-STN-ub-consistency-not-checked! (ITC-STN)
  (:documentation
   "Asserts that upperbound consistency has not been checked
    for simple temporal network ITC-STN since network was last initialized."))

(defmethod ITC-STN-ub-consistency-not-checked! ((ITC-STN ITC-STN))

  "Asserts that upperbound consistency has not been checked
   for simple temporal network ITC-STN since network was last initialized."

  (setf (STN-ub-consistency-checked? ITC-STN) nil)
  (setf (STN-ub-inconsistent? ITC-STN) nil)
  (setf (STN-ub-conflict ITC-STN) nil)
  T)

(defgeneric STN-queue-empty? (ITC-STN)
  (:documentation
     "=> T or Nil.
   Returns T iff no elements are queued for propagation in ITC-STN.
   + ITC-STN is an incremental temporal consistency STN object."))

(defmethod stn-queue-empty? ((ITC-STN ITC-STN))
  "=> T or Nil.
   See generic method."

  (with-slots (ub-queue lb-queue event-pair-queue) itc-stn
    (and (queue-empty? ub-queue)
         (queue-empty? lb-queue)
         (queue-empty? event-pair-queue))))

(defmacro ITC-STN-ub-inconsistent! (ITC-STN)

  "Asserts that upperbound consistency has been checked
   and STN is inconsistent."

  `(setf (STN-ub-inconsistent? ,ITC-STN) 't))

(defun itc-conflict-constraints (conflict-d-edges)

  "Given a list of distance edges that form a conflict,
   that is, the edges form a loop with a negative total edge weight.
   return a list of constraints that the d-edges are part of."

  (mapcar #'d-edge-constraint conflict-d-edges))
