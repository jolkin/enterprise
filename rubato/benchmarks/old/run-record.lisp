;;;; This file contains a struct for recording the properties and
;;;; statistics of a solving a single instance of a probabilistic
;;;; scheduling scenario.

(in-package #:rubato/benchmarks/old)

(defclass run-record ()
  ((id
    :accessor id)
   (cc-bound
    :accessor cc-bound)
   (num-controllable
    :accessor num-controllable)
   (num-uncontrollable
    :accessor num-uncontrollable)
   (feasiblep
    :accessor feasiblep)
   (total-runtime
    :accessor total-runtime)
   (percent-master-runtime
    :accessor percent-master-runtime)
   (percent-subproblem-runtime
    :accessor percent-subproblem-runtime)
   (num-iterations
    :accessor num-iterations
    :initform 0)
   (master-runtimes
    :accessor master-runtimes
    :initform (list 0))
   (subproblem-runtimes
    :accessor subproblem-runtimes
    :initform (list 0))))

;; (defvar *run-record* nil)

;; (defmacro record-run-time (&rest body)
;;   (let ((master-start (gensym "master-start-"))
;;         (master-end (gensym "master-end-")))
;;     `(if (not (null *run-record*))
;;          (let ((,master-start (get-internal-run-time)))
;;            ,@body
;;            (setf ,master-end (get-internal-run-time))
;;            (nconc (master-runtimes *run-record*)
;;                   (list (float (/ (- ,master-end ,master-start)
;;                                   internal-time-units-per-second)))))
;;          ,@body)))
