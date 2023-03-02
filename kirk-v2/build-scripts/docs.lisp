(in-package :cl-user)

(defun main (argv)
  (let ((swank::*buffer-readtable* *readtable*))
    (kirk-v2:update-html))
  t)
