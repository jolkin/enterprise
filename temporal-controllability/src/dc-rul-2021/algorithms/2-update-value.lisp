(in-package :temporal-controllability)

(defun update-value (h h-prime edge q parent-map positive-map)
  "
  Algorithm 2: Perform relaxation on the given edge

  Relaxation = Check if the known shortest distance to V
  can be improved by going through UI

  Input:
    h: A hash table storing the previous round's potential values
    h-prime: A hash table storing the current round's potential values
    edge: Node u → v with weight delta
    q: A priority queue storing nodes to process
    parent-map: Used for conflict extraction
    positive-map: Used for conflict extraction

  Output:
    returns two values
      T, h-prime (new potential table) if no neg cycle detected during the update
      nil, conflict otherwise
  "
  (let* ((u (edge-source edge))
         (v (edge-target edge))
         (delta (edge-weight edge))
         (h-prime-u (gethash u h-prime))
         (h-prime-v (gethash v h-prime))
         (relaxed (- h-prime-v delta)))
    
    (when (< h-prime-u relaxed)
      (setf (gethash u h-prime) relaxed)
      (setf (gethash u parent-map) edge)  

      (case (node-state q u)
        (:not-yet-in-q
         (insert-or-decrease-key q u (- (gethash u h) (gethash u h-prime))))
        (:in-q
         (insert-or-decrease-key q u (- (gethash u h) (gethash u h-prime))))
        (:processed
         ;; Negative cycle detected
         (let ((neg-cycle (build-cycle-from-parent-map u parent-map positive-map)))
           (return-from update-value
             (values nil
                     (create-temporal-conflict
                       :cycles (list neg-cycle)
                       :explanation "Negative cycle detected during LO-graph propagation")))))))
    
    ;; No negative cycle
    (values t h-prime)))