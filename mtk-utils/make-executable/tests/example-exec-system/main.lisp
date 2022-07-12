
(in-package #:example-exec-system)

#+allegro
(defmacro exit-on-error (&rest body)
  "If an error in BODY occurs, this form will print the error
     and force the application to exit with code 0."
  `(unwind-protect
       (handler-case
        (progn ,@body)
        (error (e) (format *terminal-io* "Error: ~a~%" e)))
     (cl-user::exit 0)))

#+allegro
(defun example-main ()
  (exit-on-error
   ;; (format t "~a~%" (system:command-line-arguments))
   ;; (format t "~a~%" (system:command-line-argument-count))
   (system:with-command-line-arguments
    (("h"      :short shelp)
     ("help"   :long  lhelp))
    (rest)
    ;; (declare (yignore rest))
    ;; (continue) will continue executions, but first giving the
    ;; person running the app a chance to poke around.

    ;; if the user asked for help, just print the help then return.
    (when (or shelp lhelp)
      (print-help :stream *terminal-io*)
      (cl-user::exit 0))

     (format *terminal-io* "Hello World! ~a ~%" rest))))
