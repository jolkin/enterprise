(uiop:define-package #:rmpl/environment
    (:use #:cl
          #:rmpl/doc)
  (:import-from #:atomics)
  (:import-from #:trivial-garbage))

(in-package #:rmpl/environment)

(defsection @rmpl/environment (:title "Environment")
  "Many RMPL functions and macros modify an environment. This package
introduces RMPL environments beyond the global environment. This allows
planners, compilers, etc. to have multiple (concurrent or sequential) sessions
where RMPL files are loaded into the image without worrying that the sessions
will contaminate each other.

This is currently performed entirely through package name mangling. This covers
the most common case of a planner accepting as input a set of RMPL files that
completely define the problem. Without other mitigations it will not handle
destructive modifications of existing packages. Smarter methods will hopefully
be added in the future."
  (*environment* variable)
  (*null-environment* variable)
  (make-environment function)
  (environment-find-package generic-function)
  (environment-ensure-package generic-function))

(defvar *environment-counter* (list 0))

(defclass null-environment ()
  ()
  (:documentation
   "An environment that is coincident with the global Common Lisp environment."))

(defclass environment ()
  ((id
    :initform (atomics:atomic-incf (car *environment-counter*))
    :reader environment-id)
   (package-prefix
    :reader environment-package-prefix)
   (packages
    :initform (make-hash-table :test 'equal)
    :reader environment-packages))
  (:documentation
   "A separate environment that maps package names to mangled packages."))

(defmethod initialize-instance :after ((env environment) &key)
  (setf (slot-value env 'package-prefix) (uiop:strcat
                                          (uiop:standard-case-symbol-name "rmpl-environments/")
                                          (princ-to-string (environment-id env))
                                          "/")))

(defvar *null-environment* (make-instance 'null-environment))

(defvar *environment* *null-environment*)

(defun make-environment ()
  (let* ((out (make-instance 'environment))
         (package-ht (environment-packages out)))
    (tg:finalize out (lambda ()
                       (loop :for p :being :the :hash-values :of package-ht
                             :do (handler-bind ((package-error #'continue))
                                   (delete-package p)))))
    out))

(defgeneric environment-find-package (environment package-designator))

(defmethod environment-find-package ((env null-environment) package-designator)
  (find-package package-designator))

(defmethod environment-find-package ((env environment) package-designator)
  (let ((package-name (string package-designator)))
    (or
     (gethash package-name (environment-packages env))
     (find-package package-name))))

(defgeneric environment-ensure-package (environment name &rest args))

(defmethod environment-ensure-package ((env null-environment) name &rest args)
  (apply #'uiop:ensure-package name args))

(defmethod environment-ensure-package ((env environment) name &rest args)
  (let* ((package-name (string name))
         (mangled-name (concatenate 'string (environment-package-prefix env) package-name)))
    (setf (gethash package-name (environment-packages env))
          (apply #'uiop:ensure-package mangled-name args))))
