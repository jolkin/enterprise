(in-package :enterprise-cli)

(defvar *version* "unknown")

(unix-opts:define-opts
  (:name :help
   :description "Print this help text"
   :short #\h
   :long "help")
  (:name :version
   :description "Version"
   :short #\v
   :long "version"))

(defun main (argv)
  "Greet someone, or something."
  (declare (ignore argv))
  (multiple-value-bind (options free-args)
      (unix-opts:get-opts)
    (cond
      ((getf options :help)
       (unix-opts:describe
        :prefix "A Hello World program."
        :args "WHOM"))

      ((getf options :version)
       (write-line *version*))

      (t (write-line (greet (first free-args))))))

  (uiop:quit))
