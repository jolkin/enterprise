;;;; RMPL-Test System Definition.

#-:asdf3.1
(error "Requires ASDF >=3.1")

(defsystem #:rmpl-test
  :version (:read-file-form "version.lisp-expr")
  :class :package-inferred-system
  :pathname "test"
  :depends-on (#:rmpl-test/rmpl-test))
