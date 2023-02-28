(defsystem #:opsat-v3-asdf
  :name "OPSAT-V3 ASDF"
  :version (:read-file-form "version.lisp-expr")
  :description "MARS Toolkit: OPSAT-V3 - Paper over shortcomings in ASDF"
  :author "Eric Timmons <etimmons@mit.edu>"
  :maintainer "Eric Timmons <etimmons@mit.edu>"
  ;; Escalate non-deferrable style warnings to errors.
  #-ecl :around-compile
  #-ecl (lambda (thunk)
          (handler-bind ((style-warning (lambda (c)
                                          (error c))))
            (funcall thunk)))
  :pathname "asdf"
  :depends-on ("asdf-release-ops")
  :components
  ((:file "package")
   (:file "op" :depends-on ("package"))))
