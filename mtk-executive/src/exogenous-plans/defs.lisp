(in-package #:mtk-executive)

(defsection @mtk-executive-exogenous-plans-defs (:title "Exogenous Plan Definitions")
  "Exogenous plans"

  (exogenous-plan class)

  (registered-exogenous-plan-class-names function)
  (exogenous-plan-class-name-for-json-name function))

(defvar *exogenous-plan-classes* ())

(defvar *exogenous-plan-class-json-names* ()
  "An alist mapping a json name (string) to an exogenous plan class name.")

(defun register-exogenous-plan-class (class-name &key (json-name (str:camel-case (string class-name))))
  "Register an exogenous plan type of class CLASS-NAME."
  (let ((json-pair (assoc json-name *exogenous-plan-class-json-names* :test #'equal)))
    (when (and (not (null json-pair))
               (not (eql (cdr json-pair) class-name)))
      (cerror "Replace existing mapping"
              "~S is already registered with JSON name ~A" class-name json-name))
    (if (null json-pair)
        (push (cons json-name class-name) *exogenous-plan-class-json-names*)
        (setf (cdr json-pair) class-name))
    (pushnew class-name *exogenous-plan-classes*)))

(defun registered-exogenous-plan-class-names ()
  "Returns a fresh list containing the names of all registered exogenous plan classes."
  (copy-list *exogenous-plan-classes*))

(defun exogenous-plan-class-name-for-json-name (json-name)
  (cdr (assoc json-name *exogenous-plan-class-json-names* :test #'equal)))

(defclass exogenous-plan ()
  ()
  (:documentation
   "The base class for all exogenous plans."))

(defmacro define-exogenous-plan-class (name superclasses direct-slots &body options)
  `(progn
     (defclass ,name ,(or superclasses (list 'exogenous-plan))
       ,direct-slots
       ,@options)
     (register-exogenous-plan-class ',name)))
