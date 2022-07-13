;;;; MTK-ASDF System Definition

(defsystem #:mtk-asdf
  :description "ASDF bootstrapping for MTK systems"
  :pathname "mtk-asdf/src"
  :version "0.1.1"
  :depends-on (#:asdf-release-ops
               #:trivial-features)
  :components ((:file "package")
               (:file "semver" :depends-on ("package"))
               (:file "system" :depends-on ("package"))
               (:file "version" :depends-on ("package" "semver" "system"))))
