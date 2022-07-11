(uiop:define-package #:rmpl/reader
    (:use #:cl
          #:rmpl/doc
          #:rmpl/environment)
  (:import-from #:eclector.reader)
  (:import-from #:eclector.concrete-syntax-tree)
  (:import-from #:reader-interception))

(in-package #:rmpl/reader)

(defsection @rmpl/reader (:title "Reader")
  "Implements the reader for RMPL files. This package works with the
environment package to implement package name mangling."
  (rmpl-read-from-string function)
  (with-intercepting-rmpl-reader macro))

(defclass rmpl-client ()
  ())

(defmethod eclector.reader:interpret-symbol ((client rmpl-client) input-stream
                                             package-indicator symbol-name internp)
  (let ((real-package-indicator
          (if (stringp package-indicator)
              (environment-find-package *environment* package-indicator)
              package-indicator)))
    (call-next-method client input-stream real-package-indicator symbol-name internp)))

(defun call-with-intercepting-rmpl-reader (hint thunk)
  (let ((eclector.reader:*client* (make-instance 'rmpl-client)))
    (flet ((my-read (stream)
             (let ((result (eclector.reader:read stream nil stream t)))
               (if (eq result stream)
                   (values)
                   result))))
      (reader-interception:with-reader-interception (hint #'my-read)
        (funcall thunk)))))

(defmacro with-intercepting-rmpl-reader ((hint) &body body)
  `(call-with-intercepting-rmpl-reader ,hint (lambda () ,@body)))

(defun rmpl-read-from-string (string &optional (eof-error-p t) eof-value)
  (with-intercepting-rmpl-reader (string)
    (read-from-string string eof-error-p eof-value)))
