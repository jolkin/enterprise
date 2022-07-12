(in-package #:mtk-executive)

(defsection @mtk-executive-goals-rmpl (:title "RMPL Goals")
  "Goals specified as RMPL control programs."

  (rmpl-control-program-goal class)
  (goal-function-of (reader rmpl-control-program-goal))
  (goal-function-args-of (reader rmpl-control-program-goal))

  (rmpl-files-control-program-goal class))

(define-goal-class rmpl-control-program-goal ()
  ((function-designator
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
  (setf (slot-value goal 'function) (ensure-rmpl-function
                                     (rmpl-control-program-goal-function-designator goal))))

(define-goal-class rmpl-files-control-program-goal (rmpl-control-program-goal)
  ((files
    :initarg :files)
   (env
    :initform (rmpl:make-environment))))

(defmethod initialize-instance :after ((goal rmpl-files-control-program-goal) &key)
  (with-slots (files env) goal
    (let ((rmpl:*environment* env))
      (dolist (f files)
        (etypecase f
          (pathname
           (rmpl:load-rmpl f))
          (string
           (with-input-from-string (s f)
             (rmpl:load-rmpl s))))))))

(defmethod slot-unbound :around (class (goal rmpl-files-control-program-goal)
                                 (slot-name (eql 'function)))
  (with-slots (env) goal
    (let ((rmpl:*environment* env))
      (call-next-method))))
