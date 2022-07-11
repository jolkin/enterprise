;;;; RMPL System Definition.

#-:asdf3.1
(error "Requires ASDF >=3.1")

;; The lines commented out below need to be fixed in order to build executables

;;(load-system "mtk-asdf")

(defsystem #:rmpl
  :version (:read-file-form "rmpl/version.lisp-expr")
  ;;:defsystem-depends-on ((:version #:mtk-asdf "0.1.1"))
  :class "package-inferred-system"
  :pathname "rmpl/src"
  :entry-point "rmpl/cli/compile:main"
  ;; :build-operation "asdf-release-ops:dynamic-program-op"
  ;; :build-pathname #-os-windows "../build/bin/rmpl" #+os-windows "../build/bin/rmpl.exe"

  :in-order-to ((test-op (load-op "rmpl-test"))
                ;; (asdf-release-ops:perform-program-image-op (load-op "rmpl/cli"))
                )

  :perform (test-op (op c) (unless (symbol-call :fiveam :run! :rmpl)
                             (error "Test failure")))
  :depends-on (#:rmpl/rmpl
               (:version #:odo "0.5.0"))

  ;; :release-staging-directory "../build/release-staging/"
  ;; :release-directory "../releases/"
)

(asdf:register-system-packages :closer-mop '(#:c2mop))
(asdf:register-system-packages :3bmd-ext-definition-lists '(#:3bmd-definition-lists))
(asdf:register-system-packages :eclector '(#:eclector.reader))
(asdf:register-system-packages :eclector-concrete-syntax-tree '(#:eclector.concrete-syntax-tree))
