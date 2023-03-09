(asdf:defsystem :mtk-graph-graph2dot
  :name "mtk-graph-graph2dot"
  :version (:read-file-form "version.lisp-expr")
  :description "MERS Toolkit: Graph to Dot"
  :author "Seung H. Chung"
  :maintainer "MIT MERS Group"
  :depends-on (:mtk-graph)
  :pathname "graph2dot"
  :serial t
  :components ((:file "package")
               (:file "graph2dot"))
  :in-order-to ((asdf:test-op (asdf:load-op "mtk-graph-graph2dot/test")))
  :perform (asdf:test-op (op c) (uiop:symbol-call :fiveam :run! :mtk-graph-graph2dot)))



(asdf:defsystem "mtk-graph-graph2dot/test"
  :version (:read-file-form "version.lisp-expr")
  :description "Tests of MTK Graph Graph2Dot System"
  :pathname "graph2dot"
  :depends-on (#:fiveam
               #:mtk-graph-graph2dot)
  :components
  ((:file "package")

   (:file "graph2dot-test" :depends-on ("package"))))
