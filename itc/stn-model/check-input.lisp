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


;;;   ***
;;;   *** Error Checking
;;;   ***

(defun check-legal-bounds! (start end lb ub)

  "Returns true if and only if LB and UB are legal event
   upper and lower bounds."

  (cond ((not (bound? ub))
         (error "Illegal constraint between ~a and ~a, ub ~a isn't a real."
                start end ub))
        ((not (bound? lb))
         (error "Illegal constraint between ~a and ~a, lb ~a isn't a real."
                start end lb))
        ((b> lb ub)
         (error "Illegal constraint between ~a and ~a, ub ~a below lb ~a."
                start end ub lb)))
  t)
