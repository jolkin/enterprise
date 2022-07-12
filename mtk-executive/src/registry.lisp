(in-package #:mtk-executive)

(defsection @mtk-executive-registry (:title "Executive Registry")
  "This section describes the global registry of executive types loaded into
the image."
  (registered-executive-class-names function))

(defvar *executive-classes* ())

(defun register-executive-class (class-name)
  "Register an executive type of class CLASS-NAME."
  (pushnew class-name *executive-classes*))

(defun registered-executive-class-names ()
  "Returns a fresh list containing the names of all registered executive
classes."
  (copy-list *executive-classes*))
