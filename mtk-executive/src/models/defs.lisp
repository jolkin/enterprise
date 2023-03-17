(in-package #:mtk-executive)

(defsection @mtk-executive-models-defs (:title "Model Definitions")
  "Models"

  (model class)

  (registered-model-class-names function)
  (model-class-name-for-json-name function))

(defvar *model-classes* ())

(defvar *model-class-json-names* ()
  "An alist mapping a json name (string) to a model class name.")

(defun register-model-class (class-name &key (json-name (str:camel-case (string class-name))))
  "Register a model type of class CLASS-NAME."
  (let ((json-pair (assoc json-name *model-class-json-names* :test #'equal)))
    (when (and (not (null json-pair))
               (not (eql (cdr json-pair) class-name)))
      (cerror "Replace existing mapping"
              "~S is already registered with JSON name ~A" class-name json-name))
    (if (null json-pair)
        (push (cons json-name class-name) *model-class-json-names*)
        (setf (cdr json-pair) class-name))
    (pushnew class-name *model-classes*)))

(defun registered-model-class-names ()
  "Returns a fresh list containing the names of all registered model classes."
  (copy-list *model-classes*))

(defun model-class-name-for-json-name (json-name)
  (cdr (assoc json-name *model-class-json-names* :test #'equal)))

(defclass model ()
  ()
  (:documentation
   "The base class for all models."))

(defmacro define-model-class (name superclasses direct-slots &body options)
  `(progn
     (defclass ,name ,(or superclasses (list 'model))
       ,direct-slots
       ,@options)
     (register-model-class ',name)))
