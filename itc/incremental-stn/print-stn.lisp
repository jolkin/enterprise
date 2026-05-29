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


;;;   ***
;;;   *** Print Functions
;;;   ***

(defmethod print-stn! ((stn itc-stn) &optional (print-removed? t))

  "For simple temporal network STN, enumerates the events,
   distance edges, and bounds of STN."

  (format t "~2%STN ~a:" stn)
  (format t "~%  Event bounds:~%    ")
  (loop with i = 0
      for e in (stn-events stn)
      do (setq i (+ i 1))
       (format t "~A in [~A,~A], " e (event-lb e)(event-ub e))
       ;; Every fourth event, hit return.
      when (= i 4)
      do (setq i 0)
         (format t "~%    "))
  (format t "~%  Constraints (* denotes active):~%    ")
  (loop with i = 0
      for c in (constraint-system-constraints stn)
      do (setq i (+ i 1))
         (cond ((and (constraint-removed?  c)
                     print-removed?)

                (format t "~a [out], " c))

               ((stc-active? c)

                (format t "~a *, " c))

               (:otherwise

                (format t "~a, " c)))

     ;; Every third constraint, hit return.
      when (= i 3)
      do (setq i 0)
         (format t "~%    "))

  (format t "~%  D-edges:~%    ")
  (loop with i = 0
      for e in (stn-events stn)
      do (loop for d in (event-successors e)
             do (setq i (+ i 1))
                (if (and print-removed?
                         (d-edge-removed? d))
                    (format t "~A>~A:~A[out], "
                            (d-edge-start d)(d-edge-end d) (d-edge-ub d))
                  (format t "~A>~A:~A, "
                          (d-edge-start d)(d-edge-end d) (d-edge-ub d)))
            ;; Every fourth edge, hit return.
             when (= i 4)
             do (setq i 0)
                (format t "~%    ")))
  (format t "~%"))
