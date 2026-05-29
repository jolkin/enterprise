(in-package :temporal-controllability)

(defun bellman-ford-with-conflict-extraction (nodes edges positive-map)
  "
  Run Bellman-Ford on nodes and edges

  Input:
    nodes: Nodes to process
    edges: Edges to process
    positive-map: Maps edge to constraint tuple (constraint, lb/ub, +/-)
  
  Output:
    two values:
      T, hash table of potentials if no neg cycle detected
      nil, temporal-conflict else
  "
  (let ((potentials (make-hash-table :test #'equal))
        (parents (make-hash-table :test #'equal)))
  
    ;; Potentials start at zero
    (dolist (node nodes)
      (setf (gethash node potentials) 0))

    ;; Relax edges up to n-1 times
    (loop for i from 1 below (length nodes) do
          (let ((made-update nil))
            (dolist (edge edges)
              (let* ((u (edge-source edge))
                     (v (edge-target edge))
                     (w (edge-weight edge))
                     (new-potential (+ (gethash u potentials) w)))
                (when (< new-potential (gethash v potentials))
                  (setf (gethash v potentials) new-potential
                        (gethash v parents) edge)  ;; store edge for reconstruction
                  (setf made-update t))))
            ;; Early exit if no updates
            (unless made-update (return))))

    ;; Extra pass to detect negative cycles
    (dolist (edge edges)
      (let* ((source (edge-source edge))
             (target (edge-target edge))
             (weight (edge-weight edge))
             (new-potential (+ (gethash source potentials) weight)))
        (when (< new-potential (gethash target potentials))
          ;; Negative cycle detected — reconstruct with constraints
          (let ((cycle (build-cycle-from-parent-map target parents positive-map)))
            (return-from bellman-ford-with-conflict-extraction
              (values nil
                      (create-temporal-conflict
                        :cycles (list cycle)
                        :explanation "Bellman-Ford detected a negative cycle")))))))

    ;; No negative cycle — return potentials
    (values t potentials)))