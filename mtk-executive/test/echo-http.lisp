(in-package #:mtk-executive-test)

(para:define-test simple-echo-test
  (let ((echo-exec (make-instance 'exec:echo-executive :name "echo")))
    (para:is equal "echo" (exec:executive-name echo-exec)))

  (with-hunchentoot-server (base-url (make-instance 'exec:echo-executive :name "echo"))
    (let ((client (make-instance 'drakma-exec:drakma-executive-client
                                  :base-url base-url)))
      (para:is equal "echo" (exec:executive-name client)))))
