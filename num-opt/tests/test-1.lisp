;;; -*- Mode:Common-Lisp; Package:NUM-OPT; Base:10 -*-

;;; Copyright (c) 2014 Enrique Fernandez, Eric M. Timmons, Andrew Wang, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Eric M. Timmons.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.


(in-package :num-opt)

(deftest (test-1 :num-opt) ()
  (let* ((prob (make-num-opt-problem))
         (var1 (add-continuous-variable! prob :name "x"))
         (var2 (add-integer-variable! prob :name "y"))
         (var3 (add-binary-variable! prob :name "z"))
         solver
         sol)

    (add-constraint! prob :expression (make-instance 'expression)
                     :ub 19.5)
    (add-constraint! prob :expression (make-instance 'expression)
                     :lb 19.5)
    (add-constraint! prob :expression (make-instance 'expression)
                     :eql 293)
    (add-equality-constraint! prob :expression (make-instance 'expression)
                              :eql 897 :name "My-Eq-Constraint")

    (add-objective! prob
                    :expression (make-instance 'expression)
                    :maximize? nil)

    (setf solver (num-opt.solvers:get-solver prob :preferred :dummy-solver))
    (num-opt.solvers:solve solver)

    (setf sol (num-opt.solvers:get-solution solver))
    (format t "~a" prob)
    (format t "~a" sol)
    prob))
