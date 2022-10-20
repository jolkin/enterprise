(in-package #:mtk-executive)

(defsection @mtk-executive-models-rmpl (:title "RMPL Models")
  "Models specified as RMPL."

  (rmpl-model class)
  (rmpl-environment-of (reader rmpl-model)))

(define-model-class rmpl-model ()
  ((env
    :initarg :env
    :reader rmpl-environment-of))
  (:documentation
   "A model in RMPL."))
