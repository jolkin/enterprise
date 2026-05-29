(in-package :temporal-controllability)

(defun phase1 (stnu c q glo loc upper-delta-c uc-stack)
  "
  Algorithm 3: Phase1

  Process a UC edge (with contingent node C and link duration upper-delta-c)

  Input:
    stnu: A stnu wrapper
    c: The contingent node of the UC edge to process
    q: A priority queue storing nodes to process
    glo: A global structure
    loc: A local structure
    upper-delta-c: Duration of the contingent link (A, lb, ub, C) = (ub-lb)
    uc-stack: Stack of uc edge being processed

  Output:
    Returns two values:
      T, nil if stnu is dynamically controllable
      nil, conflict otherwise
  "
  (let ((h (global-struct-pf glo))
        (st (global-struct-status glo))
        (parent-map (make-hash-table :test 'eq))
        (positive-map (stnu-positive-map stnu)))

    ;; Reset local structure
    (clrhash (local-struct-uuce loc))

    (loop until (queue-empty-p q)
      do (multiple-value-bind (x key-x) (extract-min-node q)
           (let ((lower-delta-xc (- key-x (gethash x h))))
             (let ((ex (uc-edge-from-atp stnu x)))
               (when (< lower-delta-xc (gethash x (local-struct-dist loc)))
                 (setf (gethash x (local-struct-dist loc)) lower-delta-xc)
                 ;; Back-propagate when weight x_c < upper delta c
                 (when (< lower-delta-xc upper-delta-c)
                   (cond
                     ;; Case 1: Negative CC-loop
                    ((equal x c)
                    (if (< lower-delta-xc 0)
                        (progn
                          (setf (gethash x parent-map) ex)
                          (let ((neg-cycle (build-cycle-from-parent-map x parent-map positive-map)))
                            (return-from phase1
                              (values nil
                                      (create-temporal-conflict
                                        :cycles (list neg-cycle)
                                        :explanation "Negative CC-loop detected in Phase1")))))
                        (setf (local-struct-cc-loop loc) t)))

                     ;; Case 2: UC-edge not started
                     ((and ex (eq (gethash ex st) :not-yet))
                      (setf (gethash (list ex x) (local-struct-uuce loc)) t))

                    ;; Case 3: UC-edge already started
                    ((and ex (eq (gethash ex st) :started))
                      (let* ((idx (position ex uc-stack :test #'eq))
                            (cycle-edges (if idx (subseq uc-stack idx) (list ex)))
                            (cycle (build-cycle-from-edges cycle-edges positive-map))
                            (conflict (create-temporal-conflict
                                      :cycles (list cycle)
                                      :explanation "Cycle of interruptions detected in Phase1")))
                      (return-from phase1 (values nil conflict))))

                     ;; Case 4: Relax LO edges (bypasses)
                     (t
                      (let ((candidates (apply-reduction-rules stnu x c upper-delta-c lower-delta-xc)))
                        (dolist (cand candidates)
                          (destructuring-bind (w lower-delta-wc orig-edge) cand
                            ;; compare with current ordinary edge weight W -> C
                            (when (< lower-delta-wc (ord-edge-wt stnu w c))
                              (setf (gethash w parent-map) orig-edge)
                              (let ((new-key (+ lower-delta-wc (gethash w h))))
                                (insert-or-decrease-key q w new-key))))))))))))))

    (values t nil)))
