;;; ASDF Integration for RMPL

(uiop:define-package #:rmpl/asdf
    (:use #:cl
          #:rmpl/doc
          #:rmpl/load))

(in-package #:rmpl/asdf)

(defsection @rmpl/asdf (:title "ASDF Integration")
  (rmpl-source-file class))

(defclass rmpl-source-file (asdf:source-file)
  ((type
    :initform "rmpl"))
  (:documentation
   "An RMPL source file. Loads and compiles the source file in the dynamic
context established by ~CALL-WITH-LOAD-DYNAMIC-CONTEXT~."))

(defmethod asdf:perform :around ((o asdf:compile-op) (c rmpl-source-file))
  (with-load-dynamic-context ()
    (call-next-method)))

(defmethod asdf:perform :around ((o asdf:load-op) (c rmpl-source-file))
  (with-load-dynamic-context ()
    (call-next-method)))
