(asdf:defsystem "mtk-graph-algorithms"
  :version (:read-file-form "version.lisp-expr")
  :description "MTK-Graph Algorithms"
  :author "Seung H. Chung"
  :maintainer "MIT MERS Group"
  :serial t
  :pathname "algorithms"
  :components ((:file "package")
               (:file "breadth-first-search"
                :depends-on ("package"))
			   (:file "depth-first-search"
                :depends-on ("package"))
			   (:file "topological-sort"
                :depends-on ("depth-first-search"))
			   (:file "topological-sorts-enumerate-all"
                :depends-on ("package"))
			   (:file "strongly-connected-components"
                :depends-on ("depth-first-search"))
			   (:file "all-pairs-shortest-paths"
                :depends-on ("package"))
			   (:file "single-source-shortest-path"
                :depends-on ("package")))
  :in-order-to ((asdf:test-op (asdf:load-op "mtk-graph-algorithms/test")))
  :perform (asdf:test-op (op c) (uiop:symbol-call :fiveam :run! :mtk-graph-algorithms))
  :depends-on (#:mtk-graph))
  
  

(asdf:defsystem #:mtk-graph-algorithms/test
  :name "mtk-graph-algorithms/test"
  :version (:read-file-form "version.lisp-expr")
  :description "MTK Graph Algorithms Tests"
  :pathname "algorithms/test"
  :depends-on (#:fiveam
               #:mtk-graph-algorithms)
  :components ((:file "package")

               (:file "breadth-first-search" :depends-on ("package"))
               (:file "depth-first-search" :depends-on ("package"))
               (:file "topological-sort" :depends-on ("package"))
               (:file "topological-sorts-enumerate-all" :depends-on ("package"))
               (:file "strongly-connected-components" :depends-on ("package"))
               (:file "all-pairs-shortest-paths" :depends-on ("package"))
               (:file "labeled-algorithms" :depends-on ("package"))))
