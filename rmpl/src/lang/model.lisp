;;;; This file contains the frontend macros to define models in rmpl

(uiop:define-package #:rmpl/lang/model
    (:use #:cl
          #:rmpl/doc
          #:rmpl/models
          #:rmpl/namespaces
          )
  (:import-from #:rmpl/lang/symbol-defs
                #:define-model)
  )

(in-package #:rmpl/lang/model)

(defsection @rmpl/lang/model (:title "Model"
                              :export t)
  "This section describes how to create models."
  (define-model macro)
  )

(defmacro define-model (name model-file-path &rest options)
  `(setf (symbol-model ',name)
         (make-instance 'model
                        :model-file-path ',model-file-path)))
