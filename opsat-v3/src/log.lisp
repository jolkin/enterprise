(uiop:define-package #:opsat-v3/log
  (:use #:cl
        #:alexandria
        #:opsat-v3/doc)
  #+sbcl
  (:import-from #:sb-cltl2)
  (:import-from #:log4cl))

(in-package #:opsat-v3/log)

;;; Logging framework for OPSAT-V3.

(defmacro setup-logger ()
  "This macro *must* be called in any package where the logging macros are used."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (,(uiop:find-symbol* :package-options :log)
      :category-separator "/")))

(log:config (log:category '(opsat-v3)) :tricky-console :sane :immediate-flush :own :notime)

(defsection @opsat-v3-dev/log (:title "Logging")
  "Logging framework for OPSAT-V3.

All of the logging macros will compile to noops if the DEBUG optimization level
is zero (this particular value is subject to change. Talk to the maintainers if
you rely on it)."
  (setup-logger macro)
  (log-fatal macro)
  (log-error macro)
  (log-warn macro)
  (log-info macro)
  (log-debug macro)
  (log-trace macro))

#-sbcl
(defun get-debug-level (env)
  1)

#+sbcl
(defun get-debug-level (env)
  (first (assoc-value (sb-cltl2:declaration-information 'optimize env) 'debug)))

(defmacro forward-macro (docstring from to)
  `(defmacro ,from (&rest args &environment env)
     ,docstring
     (if (zerop (get-debug-level env))
         '(progn)
         (list* (uiop:find-symbol* ,to :log) args))))

(forward-macro "Emit a logging message a priority level :FATAL" log-fatal
               :fatal)
(forward-macro "Emit a logging message a priority level :ERROR" log-error
               :error)
(forward-macro "Emit a logging message a priority level :WARN" log-warn
               :warn)
(forward-macro "Emit a logging message a priority level :INFO" log-info
               :info)
(forward-macro "Emit a logging message a priority level :DEBUG" log-debug
               :debug)
(forward-macro "Emit a logging message a priority level :TRACE" log-trace
               :trace)
