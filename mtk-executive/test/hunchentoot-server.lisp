(in-package #:mtk-executive-test)

(defun call-with-hunchentoot-server (executive thunk)
  (let ((acceptor (make-instance 'toot-exec:executive-acceptor
                                 :executive executive
                                 :prefix "/"
                                 :port 0)))
    (hunchentoot:start acceptor)
    (unwind-protect
         (funcall thunk (format nil "http://localhost:~D/" (toot:acceptor-port acceptor)))
      (hunchentoot:stop acceptor))))

(defmacro with-hunchentoot-server ((base-url-name executive) &body body)
  `(call-with-hunchentoot-server ,executive (lambda (,base-url-name) ,@body)))
