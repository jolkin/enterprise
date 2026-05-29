(in-package :temporal-controllability)

(defun forward-propagate-non-dc (stnu c upper-delta-c dist h)
  "
  Algorithm 7: Forward propagation

  When a short CC-loop is detected at C, trace forward to see if a node after C can happen before C (through reduction) = non-DC.

  Purpose:
    Checks if any ordinary or LC path from C can create a negative-weight cycle,
    indicating the network is not dynamically controllable (non-DC).

  Intuition:
    - If dist[x] < Δc, then X could occur before C.
    - If there is a path C → X with total reweighted weight < 0 for such an X,
      this forms a negative cycle through C: the LC edge is strictly reducible,
      so the STNU is not DC.

  Inputs:
    stnu           -- STNU graph structure
    c              -- contingent node (C)
    upper-delta-c  -- Δc = (ub - lb) for contingent link (A, lb, ub, C)
    dist           -- hash: backward distances from Phase 1
    h              -- hash: potential function (for reweighting)

  Returns:
    t, conflict    -- if not DC
    nil, nil       -- if DC
  "
  (let ((q           (make-priority-queue-with-status))
        (parent-map  (make-hash-table :test 'eq))
        (positive-map (stnu-positive-map stnu)))
  
    ;; Trace forward from C 
    (insert-or-decrease-key q c (- (gethash c h)))

    (loop until (queue-empty-p q)
          do (multiple-value-bind (x key-x) (extract-min-node q)
               ;: (print-all "forward prog proecessing" x)
               ;; distance-cx is the reweighted distance from C to X
               (let ((distance-cx (+ key-x (gethash x h))))
                 ;; This means X can occur before C
                 (when (< (gethash x dist) upper-delta-c)
                   ;; This means LC-edge is reducible (satisfies reduction rule conditions)
                   ;; So, the network is not DC
                   (when (< distance-cx 0)
                     (let* ((neg-cycle (build-cycle-from-parent-map x parent-map positive-map))
                           (conflict (create-temporal-conflict
                                     :cycles (list neg-cycle)
                                     :explanation "Forward propagation detects reducible LC edge → not DC")))
                       (return-from forward-propagate-non-dc (values t conflict))))
                       
                   ;; Otherwise relax outbound LC/Ordinary (LO) edges
                   (dolist (edge (get-edges-starting-at stnu x '(:lc :ordinary)))
                     (let* ((y (edge-target edge))
                            (weight (edge-weight edge))
                            (key-y (+ distance-cx weight (- (gethash y h)))))
                       (setf (gethash y parent-map) edge)
                       (insert-or-decrease-key q y key-y)))))))
    
    ;; Since LC-edge is not reducible, we did not find temporal contraction
    ;; So, network is DC
    (values nil nil)))
