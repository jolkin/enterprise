(in-package :temporal-controllability)

(defun apply-reduction-rules (stnu v c upper-delta-c lower-delta-vc)
  "
  Algorithm 4: Applies reduction rules

  Given we have an UC edge V → C, apply reduction rules to predecessors of V
  to bypass V and go directly to C.

  Input:
    stnu: STNU graph structure
    v: The intermediate node
    c: The contingent node
    upper-delta-c: Duration of the contingent link (A, lb, ub, C) = (ub-lb)
    lower-delta-vc: weight of the edge V → C

  Output:
    A list of (W lower-delta-wc orignal-edge) representing bypass candidate edges W → C
  "
  ;; Only apply reductions if the edge weight is tighter than the contingent link
  (when (>= lower-delta-vc upper-delta-c)
    (return-from apply-reduction-rules nil))
  
  (let ((results nil))
    (if (is-contingent-node stnu v)

        ;; Rule L: If V is a contingent node, bypass each incoming LC edge (A_v → V)
        ;; by creating an A_v → C candidate with weight x_v + lower-delta-vc
        (let ((lc-edges (get-edges-ending-at stnu v '(:lc))))
          (dolist (lc-edge lc-edges)
            (let ((a-v (edge-source lc-edge))
                  (x-v (edge-weight lc-edge)))
              ;; candidate bypass A_v -> C with weight x_v + lower-delta-vc
              (push (list a-v (+ x-v lower-delta-vc) lc-edge) results))))
          
        ;; Rule R: If V is an ordinary node, bypass each ordinary edge W → V 
        ;; by producing a W → C bypass with weight lower-delta-wv + lower-delta-vc
        (let ((ord-edges (get-edges-ending-at stnu v '(:ordinary))))
          (dolist (ord-edge ord-edges)
            (let ((w (edge-source ord-edge))
                  (lower-delta-wv (edge-weight ord-edge)))
              (push (list w (+ lower-delta-wv lower-delta-vc) ord-edge) results)))))

    results))
