;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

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
;;;   Hitting Sets
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Look to merge with similar functions in OpSat,
;;;   to place in a separate system, and to make more efficient.

(defun hitting-set (sets &key (test #'eql))

  "Let SETS denote a set of sets of elements, and
   TEST be a binary relation, used to determine if two
   set elements are equivalent.

   Returns Hitting Sets, a set of minimal hitting sets of SET.
   A hitting set of SETS contains at least one element from each set in SETs.
   A minimal hitting set is a hitting set, no proper subset of which is a hitting set."

  (loop with HS = '(())
     for set in sets
     do (setq HS (extend-hitting-set set HS :test test))
     finally (return HS)))

(defun extend-hitting-set (set hitting-sets &key (test #'eql))

  "Let HITTING-SETS, be a set of minimal hitting sets, covering some unnamed set of sets,
   SET denote a set of elements not yet covered by HITTING-SETS, and
   TEST be a binary relation, used to determine if two
   set elements are equivalent.

   Returns a set of minimal hitting sets that HIT (cover) SET,
   while augmenting HITTING-SETS.

   A hitting set of SETs is one containing at least one element from each set in SETS,
   A minimal hitting set of SET is a hitting set of SET such that no proper subset
   is a hitting set of SET."

  (loop with augmented-hitting-sets = '()
     for e in set

     do (loop for hs in hitting-sets
           for augmented-hs = (adjoin e hs :test test)
           do (setq augmented-hitting-sets
                    (add-set-if-minimal augmented-hs augmented-hitting-sets :test test)))

     finally (return augmented-hitting-sets)))
