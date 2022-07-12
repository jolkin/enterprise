;;; Simple dummy solver used to check interface consistency

(uiop:define-package #:num-opt/solvers/dummy
    (:use #:cl
          #:num-opt/solvers/base
          #:num-opt/models/solution))

(in-package :num-opt/solvers/dummy)


(defclass dummy-solver (numeric-solver)
  ()
  (:documentation "Simple useless solver"))

(defmethod solver-available-p ((name (eql 'dummy-solver)))
  t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; The implementation of solver interface.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod solve ((ds dummy-solver) &key &allow-other-keys)
  ;; Solve should return a status-code and keep a pointer to the
  ;; solution in the numeric-solver class
  ;; Dummy solver generates a random assignment for the problem variables
  ;; and objetive
  (let ((assignment (make-hash-table :test #'equal))
        (status-code (random 50.00)))
    (loop for var in (variables (problem ds))
       do (setf (gethash var assignment)
                (random 100.00)))
    (setf (slot-value ds 'solution)
          (make-instance 'num-opt-solution
                         :assignment assignment
                         :objective-value status-code
                         :status-code 0
                         :problem (problem ds)))
    status-code))






;; (eval-when (load)
;;   (register-solver :dummy-solver 'dummy-solver 10))
