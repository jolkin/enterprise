(in-package #:odo/model-api)

(defvar *odo-function-ht* (make-hash-table))

(defun symbol-odo-function (symbol &optional default)
  (gethash symbol *odo-function-ht* default))

(defun (setf symbol-odo-function) (new-value symbol &optional default)
  (setf (gethash symbol *odo-function-ht* default) new-value))
