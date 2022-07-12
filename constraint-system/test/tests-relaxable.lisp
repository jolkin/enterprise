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
;;;             Stand Alone Testing: Relaxable Constraint System
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftest (test1 :CS) ()

  (let* ((constraint-system
          (make-instance 'dummy-relaxable-constraint-system
                         :name 'test-1))
         (a (new-constraint constraint-system :name 'a))
         (b (new-constraint constraint-system :name 'b))
         (c (new-constraint constraint-system :name 'c))
         (d (new-constraint constraint-system :name 'd))
         (conflicts (list (list a c)))
         (constraints (list a b c d)))

    (loop for constraint in constraints
       do (insert-constraint constraint-system constraint))

    (set-conflicts! constraint-system conflicts)

;;; (format t "~% Constraints = ~a, Conflicts = ~A" constraints conflicts)

;;; (format t "~% Min-Unsat Conflicts = ~A"
;;;     (min-unsat constraint-system constraints))

    (test `((,A ,C))
      (all-conflicts-of-constraints constraint-system constraints
                                    :method :min-unsat)
;;;     (min-unsat constraint-system constraints)

      :multiple-values nil
      :test #'equal
      :fail-info "Min-Unsat Conflicts = ((A C)): expected ~a, got ~a.")

;;; (format t "~% rePlayXplain Conflict = ~A"
;;;     (rePlayXplain constraint-system constraints))

    (test `(,A ,C)
      (conflict-of-constraints constraint-system constraints
                               :method :rePlayXplain)
;;;     (rePlayXplain constraint-system constraints)
      :multiple-values nil
      :test #'equal
      :fail-info "rePlayXplain Conflict = (A C): expected ~a, got ~a.")

;;; (format t "~% Preferred-conflict-of-constraints = ~A"
;;;     (Preferred-conflict-of-constraints constraint-system constraints))

    (test `(,A ,C)
      (Preferred-conflict-of-constraints constraint-system constraints
                                         :method :PreferredConflict)
;;;     (PreferredConflict constraint-system constraints)
      :multiple-values nil
      :test #'equal
      :fail-info "PreferredConflict = (A C): expected ~a, got ~a.")

;;; (format t "~% preferred-relaxation-of-constraints = ~A"
;;;     (PreferredRelax constraint-system constraints))

    (test `(,A ,B ,D)
      (preferred-relaxation-of-constraints constraint-system constraints
                                           :method :PreferredRelax)
;;;     (PreferredRelax constraint-system constraints)
      :multiple-values nil
      :test #'equal
      :fail-info "PreferredRelax = (A B): expected ~a, got ~a.")

;;; (format t "~% LexQuicXplain Preferred Conflict = ~A"
;;;     (LexQuicXplain constraint-system constraints))

    (test `(,A ,C)
      (preferred-conflict-of-constraints constraint-system constraints
                                         :method :LexQuicXplain)
;;;     (LexQuicXplain constraint-system constraints)
      :multiple-values nil
      :test #'equal
      :fail-info " LexQuicXplain Preferred Conflict = (A C): expected ~a, got ~a.")

;;; (multiple-value-bind (E-set C-set)
;;;   (daa-min-unsat constraint-system constraints)
;;;   (format t "~% daa-min-unsat explanations = ~A, conflicts = ~A"
;;;       E-set C-set))

    (test `((((,D ,B ,A) (,C)) ((,D ,B ,C) (,A))) ((,A ,C)))
      (all-explanations-and-conflicts-of-constraints
       constraint-system constraints
       :method :daa-min-unsat)
;;;     (daa-min-unsat constraint-system constraints)
      :multiple-values t
      :test #'equal
      :fail-info "daa-min-unsat explanations = (((D B A) (C)) ((D B C) (A))), conflicts = ((A C)): expected ~a, got ~a.")

;;; (multiple-value-bind (E-set C-set)
;;;   (representativeXPlain constraint-system '() constraints)
;;;   (format t "~% representativeXPlain explanations = ~A, conflicts = ~a"
;;;       E-set C-set))

    (test `((((,D ,B ,A) (,C)) ((,D ,B ,C) (,A))) ((,A ,C)))
      (representative-explanations-of-constraints constraint-system
                                                  constraints
                                                  :method :representativeXPlain)
;;;     (representativeXPlain constraint-system '() constraints)
      :multiple-values t
      :test #'equal
      :fail-info "representativeXPlain explanations = (((D B A) (C)) ((D B C) (A))), conflicts = ((A C)): expected ~a, got ~a.")

;;; (format t "~% Conflicts of representative explanations:")
;;; (loop for (relaxation exclusion e-conflicts)
;;;   in (Representative-Explanations-with-Explained-Exclusions constraint-system constraints)
;;;   do (format t "~% relaxation ~A, excludes ~a."
;;;          relaxation exclusion)
;;;      (loop for (excluded conflict) in e-conflicts
;;;        do (format t "~%   It excludes ~A because of ~a"
;;;             excluded conflict)))

    (test `((((,D ,B ,A) (,C)
              ((,C (,A))))
             ((,D ,B ,C) (,A)
              ((,A (,C)))))
            ((,A ,C)))
      (Representative-Explanations-with-Explained-Exclusions constraint-system constraints)
      :multiple-values T
      :test #'equal
      :fail-info "conflicts-of-representative explanations = ~
                      '(((D B A) (C) ((C (A)))) ((D B C) (A) ((A (C))))): expected ~a, got ~a.")))
