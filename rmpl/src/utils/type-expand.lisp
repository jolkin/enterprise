(uiop:define-package #:rmpl/utils/type-expand
    (:use #:cl)
  (:export #:type-expand))

(in-package #:rmpl/utils/type-expand)

#+sbcl
(defun type-expand (type &optional env)
  (sb-ext:typexpand type env))

#-sbcl
(error "Unknown type-expand function for this lisp.")
