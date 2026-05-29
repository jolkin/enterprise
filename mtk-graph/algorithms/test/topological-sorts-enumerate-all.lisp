(in-package #:mtk-graph-algorithms/test)

(def-suite :mtk-graph-algorithms/topological-sorts-enumerate-all :in :mtk-graph-algorithms)
(in-suite :mtk-graph-algorithms/topological-sorts-enumerate-all)


(defmethod test-top-sorts-all-1 ()
  ;; Create a directed acyclic graph (DAG)
  (let* ((g (make-top-test-dag-1)))

	;; Enumerate all possible toplogical sorts
	;; and print them out
	(topological-sorts-all g)))

(defmethod make-top-test-dag-1 ()
  (let* ((g (make-instance 'directed-graph))
		 (vertices `(a1 a2 b1 b2))
		 (edges `((a1 a2) (b1 b2))))
	(mtk-graph:add-vertices vertices g)
	(mtk-graph:add-edges edges g)
	g))
