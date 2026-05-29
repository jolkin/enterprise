(defsystem #:mtk-executive
  :version (:read-file-form "version.lisp-expr")
  :pathname "src"
  :depends-on ("40ants-doc" "alexandria" "rmpl" "bordeaux-threads" "odo" "local-time"
                            "str" "closer-mop" "prometheus"
                            "prometheus.collectors.process"
                            (:feature :sbcl "prometheus.collectors.sbcl")
                            "prometheus.exposers.hunchentoot")
  :in-order-to ((test-op (load-op "mtk-executive/test")))
  :perform (test-op (o c)
                    (unless (eql :passed
                                 (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :mtk-executive-test)))
                      (error "Tests failed")))
  :components
  ((:file "package")
   (:module "api"
    :depends-on ("package")
    :components ((:file "api")
                 (:file "context")
                 (:file "executive")))
   (:module "clock"
    :depends-on ("package")
    :components ((:file "defs")
                 (:file "wall-clock" :depends-on ("defs"))
                 (:file "simulated" :depends-on ("defs"))
                 (:file "scaled" :depends-on ("defs"))
                 (:file "scaled-wall-clock" :depends-on ("defs"))
                 (:file "clock")))
   (:module "models"
    :depends-on ("package")
    :components ((:file "defs")
                 (:file "rmpl" :depends-on ("defs"))
                 (:file "models" :depends-on ("rmpl"))))
   (:module "goals"
    :depends-on ("package")
    :components ((:file "defs")
                 (:file "rmpl" :depends-on ("defs"))
                 (:file "state-plan" :depends-on ("defs"))
                 (:file "goals")))
   (:module "exogenous-plans"
    :depends-on ("package")
    :components ((:file "defs")
                 (:file "rmpl" :depends-on ("defs"))
                 (:file "state-plan" :depends-on ("defs"))))
   (:module "executive-mixins"
    :depends-on ("package" "api")
    :components ((:file "join-thread-callback")
                 (:file "prometheus")))
   (:file "simple-executive" :depends-on ("api" "clock" "executive-mixins"))
   (:file "subprocess-executive" :depends-on ("api" "goals" "registry" "simple-executive"))
   (:file "echo-executive" :depends-on ("api" "goals" "simple-executive" "registry"))
   (:module "wrappers"
    :depends-on ("api")
    :components ((:file "accepting")
                 (:file "wrappers")))
   (:file "registry" :depends-on ("package" "utils"))
   (:file "utils")
   (:file "rmpl" :depends-on ("package"))
   (:file "mtk-executive"
    :depends-on ("package"))))

(defsystem #:mtk-executive/doc
  :version (:read-file-form "version.lisp-expr")
  :pathname "src"
  :depends-on ("40ants-doc-full" "mtk-executive")
  :components ((:file "doc")))

(defsystem #:mtk-executive/test
  :version (:read-file-form "version.lisp-expr")
  :pathname "test"
  :depends-on ("mtk-executive"
               "mtk-executive+drakma" "mtk-executive+hunchentoot"
               "mockingbird" "parachute")
  :components ((:file "package")
               (:file "clock")
               (:file "hunchentoot-server" :depends-on ("package"))
               (:file "echo-http" :depends-on ("hunchentoot-server"))
               (:file "prometheus" :depends-on ("hunchentoot-server"))))
