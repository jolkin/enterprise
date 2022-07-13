(defsystem #:mtk-executive+drakma
  :description "Drakma wrapper for executives."
  :version (:read-file-form "version.lisp-expr")
  :pathname "drakma"
  :components
  ((:file "package")
   (:file "executive" :depends-on ("package")))
  :depends-on ("drakma"
               "jsown"
               "mtk-executive"))
