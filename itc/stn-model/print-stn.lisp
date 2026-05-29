;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-10 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)


;;;   ***
;;;   *** Print Functions
;;;   ***

;;; To Do:
;;; o Generalize to print-network!, and move to essential-state-constraint-system.
(defgeneric print-stn! (stn &optional print-removed?)
  (:documentation
   "For simple temporal network STN, enumerates the events,
    distance edges, and bounds of STN."))

(defmethod print-stn! ((stn stn) &optional (print-removed? t))

  "For simple temporal network STN, enumerates the events,
   distance edges, and bounds of STN."
  ;;make print-remove? error go away
  (when print-removed?)
  (format t "~2%STN ~a:" stn)
  (format t "~%  Event bounds:~%    ")
  (loop with i = 0
      for e in (stn-events stn)
      do (setq i (+ i 1))
         (format t "~A in [~A,~A], " e (event-lb e)(event-ub e))
      when (= i 4)
      do (setq i 0)
         (format t "~%    "))
  (format t "~%  Constraints:~%    ")
  (loop with i = 0
      for c in (constraint-system-constraints stn)
      do (setq i (+ i 1))
         (format t "~a, " c)
      when (= i 3)
      do (setq i 0)
         (format t "~%    "))

  (format t "~%  D-edges:~%    ")
  (loop with i = 0
      for e in (stn-events stn)
      do (loop for d in (event-successors e)
             do (setq i (+ i 1))
                (format t "~A>~A:~A, "
                        (d-edge-start d)(d-edge-end d) (d-edge-ub d))
             when (= i 4)
             do (setq i 0)
                (format t "~%    ")))
  (format t "~%"))
