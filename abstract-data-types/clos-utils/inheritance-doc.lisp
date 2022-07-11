(in-package #:clos-utils)

(defun generate-inheritance-doc (function-list)
  "Creates a CSV file tracking the "
  (declare (ignore function-list))
  (do-symbols (sym)
    (when (fboundp sym)
      (format t "~a ~a~%" sym (symbol-function sym))
      (when (typep (symbol-function sym) 'standard-generic-function)
        #+nil
        (format t "~a ~a~%" sym (symbol-function sym))))))
