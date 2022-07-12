;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2010 Brian C. Williams, MIT.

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
;;;   Manipulating Sets
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(defun singleton? (set)

  "let SET be a list of elements.
   Returns true iff SET contains one element."

  (eql (length set) 1))

(defun equal-sets? (set1 set2 &key (test #'eql))

  "Let SET1 and SET2 denote sets of elements, and
   TEST be a binary relation, used to determine
   if two set elements are equivalent.

   Returns T iff set1 and set2 are equivalent and nil otherwise.
   Set elements do not need to appear in the same order."
  (set-equal set1 set2 :test test))

(defun contains-set? (set set-of-sets &key (test #'eql))

  "Let SET be a set of elements,
   set-OF-SETS be a set whose elements are sets of elements, and
   TEST be a binary relation, used to determine
   if two set elements are equivalent.

   Returns T iff SET is an element of SET-OF-SETS."
  (loop for e in set-of-sets
     thereis (equal-sets? set e :test test)))

(defun add-unique-element (e set)

  "Adds E to set SET, where E is guaranteed to
   not already be contained in SET."

  (cons e set))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Sets of Minimal Sets
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun superset-of-set-element? (D A  &key (test #'eql))

  "Let D be a set of elements,
   let A be a set of sets of elements, and
   TEST be a binary relation, used to determine
   if two set elements are equivalent.

   Returns T iff an element of A exists that is
   a subset of D."

  (loop for s in A
     thereis (subsetp s D :test test)))

(defun add-set-if-minimal (set sets &key (test #'eql))

  "Let SET be a set,
   SETS be a set of sets, and
   TEST be a binary relation, used to determine if two
   set elements are equivalent.

   Returns SETS, augmented by SET,
   unless SET is a superset of some element of SETS."

  (unless (superset-of-set-element? set sets :test test)
    (setq sets
          (add-unique-element set sets)))
  sets)
