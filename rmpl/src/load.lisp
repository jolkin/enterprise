;;; Easy loading and compiling of RMPL files in the correct dynamic context.

(uiop:define-package #:rmpl/load
    (:use #:cl
          #:rmpl/doc
          #:rmpl/environment
          #:rmpl/reader)
  (:import-from #:rmpl/user))

(in-package #:rmpl/load)

(defsection @rmpl/load (:title "Loading and compiling RMPL files")
  "Convenience functions for loading and compiling RMPL code in the correct
dynamic context."
  (load-rmpl function)
  (compile-rmpl-file function)
  (call-with-load-dynamic-context function)
  (with-load-dynamic-context macro))

(defun call-with-load-dynamic-context (thunk)
  "Call ~THUNK~ in a dynamic context with ~*PACKAGE*~ bound to the ~RMPL-USER~
package."
  (let ((*package* (find-package :rmpl-user)))
    (funcall thunk)))

(defmacro with-load-dynamic-context (() &body body)
  "Convenience macro for ~CALL-WITH-LOAD-DYNAMIC-CONTEXT~."
  `(call-with-load-dynamic-context (lambda () ,@body)))

(defun load-rmpl (pathspec
                  &rest args
                  &key verbose print if-does-not-exist external-format
                  &allow-other-keys)
  "~LOAD~ ~PATHSPEC~ with ~*PACKAGE*~ rebound to the ~RMPL-USER~ package."
  (declare (ignore verbose print if-does-not-exist external-format))
  (with-intercepting-rmpl-reader ((pathname pathspec))
    (with-load-dynamic-context ()
      (apply #'load pathspec args))))

(defun compile-rmpl-file (input-file
                          &rest args
                          &key output-file verbose print external-format
                          &allow-other-keys)
  "~COMPILE-FILE~ ~INPUT-FILE~ with ~*PACKAGE*~ rebound to the ~RMPL-USER~
package."
  (declare (ignore output-file verbose print external-format))
  (unless (eq *environment* *null-environment*)
    (cerror "Compile anyways"
            "A compiled RMPL file is unlikely to work as expected unless compiled (and then subsequently loaded) in the null environment."))
  (with-load-dynamic-context ()
    (apply #'compile-file input-file args)))
