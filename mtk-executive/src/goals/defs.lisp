(in-package #:mtk-executive)

(defsection @mtk-executive-goals-defs (:title "Goal Definitions")
  "Goals specified as RMPL control programs."

  (goal class)

  (registered-goal-class-names function)
  (goal-class-name-for-json-name function))

(defvar *goal-classes* ())

(defvar *goal-class-json-names* ()
  "An alist mapping a json name (string) to a goal class name.")

(defun register-goal-class (class-name &key (json-name (str:camel-case (string class-name))))
  "Register a goal type of class CLASS-NAME."
  (let ((json-pair (assoc json-name *goal-class-json-names* :test #'equal)))
    (when (and (not (null json-pair))
               (not (eql (cdr json-pair) class-name)))
      (cerror "Replace existing mapping"
              "~S is already registered with JSON name ~A" class-name json-name))
    (if (null json-pair)
        (push (cons json-name class-name) *goal-class-json-names*)
        (setf (cdr json-pair) class-name))
    (pushnew class-name *goal-classes*)))

(defun registered-goal-class-names ()
  "Returns a fresh list containing the names of all registered goal classes."
  (copy-list *goal-classes*))

(defun goal-class-name-for-json-name (json-name)
  (cdr (assoc json-name *goal-class-json-names* :test #'equal)))

(defclass goal ()
  ()
  (:documentation
   "The base class for all goals."))

(defmacro define-goal-class (name superclasses direct-slots &body options)
  `(progn
     (defclass ,name ,(or superclasses (list 'goal))
       ,direct-slots
       ,@options)
     (register-goal-class ',name)))
