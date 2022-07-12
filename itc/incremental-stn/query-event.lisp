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

(defgeneric event-time-bounds
    (event constraint-system)
  (:documentation
   "Returns (values LB UB), where lb and ub are lower and upper bounds,
    respectively, on the time that EVENT occurs, given the constraints
    that are currently inserted into CONSTRAINT-SYSTEM."))

(defmethod event-time-bounds
    ((event itc-event) (constraint-system itc-STN))

  "Returns (values LB UB), where lb and ub are lower and upper bounds,
   respectively, on the time that EVENT occurs, given the the constraints
   that are currently inserted into CONSTRAINT-SYSTEM."

  ;; First make sure that propagation is up to date.
  (propagate! constraint-system)

  ;; Now return the bounds.
  (values (event-lb event) (event-ub event)))

(defgeneric event-support (event constraint-system)
  (:documentation
   "Returns the two constraints used by ITC to determine the
    current upper and lower bound on EVENT's time.  EVENT is
    an event of CONSTRAINT-SYSTEM.
    Returns (VALUES LB-CONSTRAINT UB-CONSTRAINT), where
    LB-CONSTRAINT and UB-CONSTRAINT are simple temporal
    constraints of CONSTRAINT-SYSTEM."))

;;; Check:
;;; o Is the following function needed?
(defmethod event-support ((event itc-event) (constraint-system ITC-STN))

  "Returns the two constraints used by ITC to determine the
   current upper and lower bound on EVENT's time.  EVENT is
   an event of CONSTRAINT-SYSTEM.
   Returns (VALUES LB-CONSTRAINT UB-CONSTRAINT), where
   LB-CONSTRAINT and UB-CONSTRAINT are simple temporal
   constraints of CONSTRAINT-SYSTEM."

  ;; First make sure that propagation is up to date.
  (propagate! constraint-system)

  ;; Now return the constraints used to directly
  ;; determine the bounds on EVENT.
  (values (event-lb-support event)
          (event-ub-support event)))

(defgeneric event-pair-time-bound
    (start end stn)
  (:documentation
   "Given STN with events START and END,
    computes the implied constraint (start,end)[l,b].
    Returns (values l b)."))

;;; Note:
;;;  o This is a loose bound.  A tighter bound can be computed using
;;;    SSSP from start.
(defmethod event-pair-time-bound
    ((start itc-event) (end itc-event) (stn itc-stn))

  "Given STN with events START and END,
   computes the implied constraint (start,end)[l,b].
   Returns (values l b)."

  ;; Note: The calls to EVENT-TIME-BOUNDS ensures that
  ;;       propagate is called.

  ;; Added by Peng: Used to initialize STN before propagation.
  ;;                Otherwise infinity occurs in the result.
  (initialize! STN)

  (multiple-value-bind (sl su)
      (event-time-bounds start STN)

    (multiple-value-bind (el eu)
        (event-time-bounds end STN)

      ;; (s,e)[l,u] subset [el-su, eu-sl] = [el, eu] - [sl, su]

      (let ((dl (bminus el su))
            (du  (bminus eu sl)))

;;;     (format t "~2%  Event ~a bounds [~a, ~a]" end el eu)
;;;     (format t "~%  Event ~a bounds [~a, ~a]" start sl su)
;;;     (format t "~%  Derived bounds (~a, ~a)[~a, ~a]"
;;;             start end (bminus el su) (bminus eu sl))

        (values dl du)))))

;;; Check:
;;; o Is the following function needed?
;;;(defmethod event-consequences ((event itc-event) (constraint-system ITC-S))
;;;
;;;  "Returns all simple temporal constraints that helped compute
;;;   the current bounds of some event, based on the bounds on EVENT."
;;;
;;;  ;; First make sure that propagation is up to date.
;;;  (propagate! constraint-system)
;;;
;;;  (event-consequences event))
