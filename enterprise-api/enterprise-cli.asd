#-:asdf3.1
(error "Requires ASDF >=3.1")

(defsystem #:enterprise-cli
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "cli" :depends-on ("package")))))
  :depends-on ("unix-opts"))

(defsystem :enterprise-cli/bin
  :depends-on (:enterprise-cli)
  :components ((:module :src
                :components ((:file "main")))))
