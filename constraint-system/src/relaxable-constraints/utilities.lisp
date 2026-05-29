;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Support Functions
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Manipulating Constraints
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun split-constraints (ordered-constraints)

  "Let ORDERED-CONSTRAINTS denote a list of constraints,
      ordered from most to least preferred.
   Returns two lists of constraints, each ordered from most to least preferred,
      such that the two lists are roughly of equal length, and
         each element of the first list is preferred over
         each element of the second list."

  (let* ((split-length (round (* (length ordered-constraints) 0.5)))
         (split1 (copy-list ordered-constraints))
         (split2 (nthcdr split-length split1)))
    (setf (cdr
           (nthcdr (1- split-length) split1))
          nil)
    (values split1 split2)))

;;; Optimization:
;;; o May allow union to be distructive, check and modify.
(defun union-disjoint-constraints (Constraints1 Constraints2)

  "Let CONSTRAINTS1 and CONSTRAINTS2 denote disjoint sets of constraints,
      ordered from most to least preferred.
   Returns the union of the two sets, while maintaining order of preferrence."

  (append Constraints1 Constraints2))
