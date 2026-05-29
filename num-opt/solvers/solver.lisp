;;; -*- Mode:Common-Lisp; Package:NUM-OPT; Base:10 -*-

;;; Copyright (c) 2012 Eric M. Timmons, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Eric M. Timmons.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(uiop:define-package #:num-opt/solvers/base
    (:use #:cl)
  (:export #:numeric-solver
           #:get-solver
           #:get-solution
           #:get-conflicts
           #:solve
           #:solver-available-p

           #:problem
           #:solution

           #:+status-optimal+
           #:+status-numeric-best+
           #:+status-infeasible+
           #:+status-unbounded+
           #:+status-other-failure+
           #:+status-other+

           #:write-to-file))

(in-package :num-opt/solvers/base)

;;; Contains the root class for a solver of numeric optimization
;;; problems.

(defclass numeric-solver ()
  ((problem
    :reader problem
    :initarg :problem
    :documentation "A reference to the problem being solved.")
   (solution
    :reader solution
    :initform nil
    :documentation "A reference to the solution obtained after solve.")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Convenience method to get first available solver
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *available-solvers* nil)
(defvar *solvers-map* (make-hash-table))

(defun register-solver (name class &optional (priority 0))
  (push (list name priority) *available-solvers*)
  (setf *available-solvers* (sort *available-solvers* #'> :key #'second))
  (setf (gethash name *solvers-map*) class))

(defun get-solver (optimization-problem &key preferred)
  (if preferred
      (funcall #'make-instance (gethash preferred *solvers-map*) :problem optimization-problem)
      (funcall #'make-instance (gethash (first (first *available-solvers*)) *solvers-map*) :problem optimization-problem)))

(defgeneric solver-available-p (solver-name)
  (:documentation "Return T if the solver named by SOLVER-NAME is available.")
  (:method ((solver-name t))
    nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Solver Constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; These are the abstracted statuses that can be returned by
;;; SOLVE. They are purposefully generic to hopefully make them
;;; broadly applicable to a number of solvers.
(defconstant +status-optimal+ :status-optimal
  "The solver has found an optimal solution.")
(defconstant +status-numeric-best+ :status-numeric-best
  "There is an optimal solution, but the solver had numerical
  difficulties finding it.")
(defconstant +status-infeasible+ :status-infeasible
  "The problem is infeasible.")
(defconstant +status-unbounded+ :status-unbounded
  "The problem is unbounded.")
(defconstant +status-other-failure+ :status-other-failure
  "Catch-all for other failures.")
(defconstant +status-other+ :status-other
  "Catch-all for a status not found in the other categories. Be
  careful if you depend on this, as a status may be moved out of this
  category and into its own at some point in the future.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Generic numeric solver interface.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric solve (solver &key &allow-other-keys)
  (:documentation "Send the problem to the solver. Returns a VALUES
  structure. The first element is the generic status (see Solver
  Constants). The second is the status as reported directly by the
  solver."))

(defmethod get-solution (solver &key &allow-other-keys)
  (solution solver))

(defgeneric get-objective-value (solver &key &allow-other-keys)
  (:documentation "Get the value of the objective function. Behavior
  undefined if SOLVE has not been successfully called."))

(defgeneric get-conflicts (solver &key &allow-other-keys)
  (:documentation "Determine which constraints and variable bounds
  result in the problem being infeasible. Returns a values
  structure with at least:

  + `INFEASIBLE?` `T` if the problem is infeasible, `NIL`
  otherwise.

  + `MINIMAL?` `T` if the returned conflict is minimal.

  + `CONFLICTING-CONSTRAINTS` if infeasible, a list of constraint
  objects that are proven to participate in the conflict.

  + `CONFLICTING-BOUNDS` if infeasible, a list of the form `((VAR1 BOUND1)...(VARN BOUNDN))`
  where each `VAR` is a varible object and each `BOUND` is either `:LOWER`, `:UPPER`, or `:BOTH`.

  Specific solvers may return more values."))

(defgeneric write-to-file (solver file &key &allow-other-keys)
  (:documentation "Write the internal representation of `SOLVER` to
  `FILE`."))
