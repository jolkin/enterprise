;;;; RMPL Integration with swank

#-:asdf3.1
(error "Requires ASDF >=3.1")

(defsystem #:rmpl+swank
  :version (:read-file-form "rmpl/version.lisp-expr")
  :pathname "rmpl/"
  :depends-on (#:rmpl/swank))
