;;;; This is part of the more-trivial-with-current-source-form project. See
;;;; README and LICENSE for more information.

(cl:in-package #:trivial-with-current-source-form)

(defmacro with-current-source-form ((form &rest forms) &body body)
  "Expands to evaluating body in a PROGN."
  (declare (ignore form forms))
  `(progn ,@body))
