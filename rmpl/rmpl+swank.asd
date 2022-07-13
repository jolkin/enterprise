;;;; RMPL Integration with swank

#-:asdf3.1
(error "Requires ASDF >=3.1")

(defsystem #:rmpl+swank
  :version (:read-file-form "version.lisp-expr")
  :depends-on (#:rmpl/swank))
