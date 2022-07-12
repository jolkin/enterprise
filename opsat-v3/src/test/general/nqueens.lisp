(uiop:define-package #:opsat-v3/test/general/nqueens
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/general/nqueens)

(def-suite :opsat-v3/general/nqueens :in :opsat-v3)
(in-suite :opsat-v3/general/nqueens)

(defvar *debug*)

(defun nqueens (n)
  (with-profiling ((concatenate 'string (format nil "~d" n) "queens"))
    (let ((csp (odo:make-csp))
          (solver)
          (x (odo:make-variable-vector n 'integer :name :x :min 0 :max (1- n))))
      (odo:state-space-add! csp x)
      (odo:add-constraint! csp
                       (odo:make-constraint (odo:all-diff x)))
      (iter
        (for i from 0 to (- n 2))
        (iter
          (for j from (1+ i) to (1- n))
          (odo:add-constraint!
           csp
           (odo:make-constraint (odo:linear-/= (list -1 1)
                                       (list (odo:state-space-get csp `(:x ,i))
                                             (odo:state-space-get csp `(:x ,j)))
                                       (- j i))))
          (odo:add-constraint!
           csp
           (odo:make-constraint (odo:linear-/= (list -1 1)
                                       (list (odo:state-space-get csp `(:x ,i))
                                             (odo:state-space-get csp `(:x ,j)))
                                       (- i j))))))
      (setf solver (make-csp-solver csp))
      (setf *debug* solver)
      (let ((sol (next-solution-with-profiling solver)))
        (mapc (lambda (c)
                (is (odo:eval-expression (odo:expression c) :state-space sol)))
              (odo:constraint-list sol))))))

(test nqueens/4
  (nqueens 4))

(test nqueens/8
  (nqueens 8))

(test nqueens/16
  (nqueens 16))

(test nqueens/24
  (nqueens 24))
