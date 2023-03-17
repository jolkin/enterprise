(uiop:define-package #:rmpl/models
    (:use #:cl
          #:alexandria
          #:rmpl/doc
          #:rmpl/namespaces/models)
  )

(in-package #:rmpl/models)

(defsection @rmpl/models (:title "Models")
  (model-file-path generic-function)
  (get-model function)
  )
(defsection @rmpl-dev/models (:title "Models")
  (model class)
  )

(defclass model ()
  ((model-file
    :accessor model-file-of)
   )
  )

(defmethod initialize-instance :after ((model model)
                                       &key model-file-path)
  (setf (model-file-of model) model-file-path)

  )

(defgeneric model-file-path (model)
  (:documentation
   "Returns the string indicating the path to the model file")
  )

(defmethod model-file-path ((model model))
  (model-file-of model)
  )

(defun get-model (name &rest args)
  (symbol-model name)
  )
()
