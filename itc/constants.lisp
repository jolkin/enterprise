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

;;; Simple Temporal Network (STN) Model

(defconstant +stn-model-class+ 'STN
  "Class denoting a Simple Temporal Network Model")

(defconstant +stn-event-space-class+ 'STN-event-space
  "Space of possible schedules of an STN, represented by
   assignments to event variables.")

(defconstant +STN-event-variable-class+ 'EVENT
  "Variable class for the STN variable type named :EVENT.")

(defconstant +stn-model-constraint-class+ 'STC
  "Class denoting a Simple Temporal Constraint for a Simple Temporal Network Model")

;;; STN with Incremental Temporal Consistency (ITC)

(defconstant +itc-stn-model-class+ 'ITC-STN
  "Class denoting a Simple Temporal Network that supports
   Incremental Temporal Consistency.")

(defconstant +itc-stn-event-space-class+ 'ITC-STN-event-space
  "Space of possible schedules of an STN, represented by
   assignments to event variables.")

(defconstant +itc-stn-event-variable-class+ 'ITC-EVENT
  "Variable class for the STN variable type named :EVENT.")

(defconstant +itc-stn-constraint-class+ 'ITC-STC
  "Class denoting a Simple Temporal Constraint for a Simple Temporal Network Model")
