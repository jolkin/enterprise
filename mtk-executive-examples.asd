(defsystem #:mtk-executive-examples
  :description "An example of an executive generating metrics with Prometheus."
  :version (:read-file-form "version.lisp-expr")
  :pathname "examples/with-prometheus"
  :depends-on ("mtk-executive" "prometheus")
  :components
  ((:file "package")
   (:file "executive" :depends-on ("package"))))
