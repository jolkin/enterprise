(defsystem #:mtk-executive+drakma
  :description "Drakma wrapper for executives."
  :version (:read-file-form "mtk-executive/version.lisp-expr")
  :pathname "mtk-executive/drakma"
  :components
  ((:file "package")
   (:file "executive" :depends-on ("package")))
  :depends-on ("drakma"
               "jsown"
               "mtk-executive"))
