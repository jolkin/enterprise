(in-package #:mtk-executive)

(defsection @mtk-executive-models-rmpl (:title "RMPL Models")
  "Models specified as RMPL."

  (rmpl-model class)
  (rmpl-environment-of (reader rmpl-model))

  (rmpl-model-of (reader rmpl-model)))


(define-model-class rmpl-model ()
  ((envs
    :initarg :env
    :reader rmpl-environment-of)
   (model
    :initarg :model

    :reader rmpl-model-of
    :documentation
   "A model in RMPL.")))
