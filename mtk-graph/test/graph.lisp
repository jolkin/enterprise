(in-package #:mtk-graph/test)

(def-suite :mtk-graph/graph :in :mtk-graph)
(in-suite :mtk-graph/graph)

(defun graph-test ()
  (let* ((e '((1 2) (1 3) (1 5) (2 4) (2 5) (3 4) (4 6)))
	 (g (make-instance 'graph)))
    (add-edges e g)
    g))

(defun directed-graph-test ()
  (let* ((e '((1 2) (1 3) (1 5) (2 4) (2 5) (3 4) (4 6)))
	 (g (make-instance 'directed-graph)))
    (add-edges e g)
    g))

(test test/graph
  (graph-test))

(test test/directed-graph
  (directed-graph-test))
  
