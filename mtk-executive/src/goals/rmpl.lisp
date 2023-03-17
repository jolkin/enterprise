(in-package #:mtk-executive)

(defsection @mtk-executive-goals-rmpl (:title "RMPL Goals")
  "Goals specified as RMPL control programs."

  (rmpl-control-program-goal class)
  (goal-function-of (reader rmpl-control-program-goal)))

(define-goal-class rmpl-control-program-goal ()
  ((env
    :initarg :env
    :reader env-of)
   (function-designator
    :initarg :function-designator
    :reader rmpl-control-program-goal-function-designator)
   (function
    :reader goal-function-of
    :documentation
    "The function object that describes this control program.")
   (function-args
    :initarg :function-args
    :reader goal-function-args-of
    :documentation
    "The arguments to the control program."))
  (:documentation
   "Describes a time evolved goal specified as an RMPL control program (that
currently must exist in the Lisp image as a function)."))

(defun ensure-rmpl-function (designator)
  (etypecase designator
    (string
     (ensure-rmpl-function (rmpl:rmpl-read-from-string designator)))
    (symbol
     (alex:ensure-function designator))
    (function
     designator)))

(defmethod slot-unbound (class (goal rmpl-control-program-goal) (slot-name (eql 'function)))
  (let ((rmpl:*environment* (env-of goal)))
    (setf (slot-value goal 'function) (ensure-rmpl-function
                                       (rmpl-control-program-goal-function-designator goal)))))
