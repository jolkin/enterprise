(defsystem #:mtk-executive+hunchentoot
  :description "Hunchentoot wrapper for executives."
  :version (:read-file-form "mtk-executive/version.lisp-expr")
  :pathname "mtk-executive/hunchentoot"
  :components
  ((:file "package")
   (:file "event-db" :depends-on ("package"))
   (:file "json" :depends-on ("package"))
   (:file "messages" :depends-on ("package"))
   (:module "endpoints"
    :depends-on ("package")
    :components ((:file "metadata")
                 (:file "contexts")))
   (:file "hunchentoot" :depends-on ("package")))
  :depends-on ("alexandria"
               "bordeaux-threads"
               "hunchentoot"
               "jsown"
               "mtk-executive"
               "str"
               "safe-queue"
               "uuid"))
