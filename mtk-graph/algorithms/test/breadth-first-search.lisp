(in-package #:mtk-graph-algorithms/test)

(def-suite :mtk-graph-algorithms/breadth-first-search :in :mtk-graph-algorithms)
(in-suite :mtk-graph-algorithms/breadth-first-search)

(defun generate-graph-from-figure-22.3 ()
  (let* ((e '((r s) (r v) (s w) (t u) (t w) (t x) (u x) (u y) (w x) (x y)))
	 (g (make-instance 'mtk-graph:graph)))
    (mtk-graph:add-edges e g)
    g))

(defun bfs-test-figure-22.3 ()
  (let ((g (generate-graph-from-figure-22.3)))
    (bfs g 's)))
