(in-package :temporal-controllability)

(defun back-propagate (stnu e glo &optional (uc-stack nil))
  "
  Algorithm 6: Back-propagation

  Back-propagates from a UC edge to reduce it away using reduction rules.

  Input:
    stnu      -- STNU graph structure
    e         -- UC (upper-case contingent) edge to reduce
    glo       -- global struct (status and potential)
    uc-stack  -- stack for detecting UC recursion cycles (used for conflict extraction)

  Output:
    t, nil                -- if DC
    nil, conflict         -- if not DC
  "
  (let ((st (global-struct-status glo))
        (h  (global-struct-pf glo))
        (positive-map (stnu-positive-map stnu)))
    
    ;; After we start processing this UC edge,
    ;; if we meet the same UC edge again before it finished processing
    ;; we have a recursion cycle = not DC
    (cond
      ((eq (gethash e st) :started)
       (let* ((idx (position e uc-stack :test #'equal))
              (cycle-edges (if idx (subseq uc-stack idx) (list e)))
              (cycle (build-cycle-from-edges cycle-edges positive-map))
              (conflict (create-temporal-conflict
                          :cycles (list cycle)
                          :explanation "UC-edge recursion detected: contingent dependency deadlock.")))
         (return-from back-propagate (values nil conflict))))
     
      ;; If already processed and we meet it again, that is OK
      ((eq (gethash e st) :done)
       (return-from back-propagate (values t nil)))
      
      ;; Start processing the edge
      (t
      (setf (gethash e st) :started)))

    (let* ((uc-stack  (cons e uc-stack))
           (a         (edge-target e))
           (c         (edge-source e))
           (bounds    (get-contingent-link-bounds stnu a c))
           (x         (link-bounds-x bounds))
           (y         (link-bounds-y bounds))
           (upper-delta-c (- y x))
           (loc       (make-local-struct (get-all-nodes stnu)))
           (q         (make-priority-queue-with-status)))

      ;; Insert ordinary LO-edges ending at C into queue
      (dolist (edge (get-edges-ending-at stnu c '(:ordinary)))
        (let ((x-node (edge-source edge))
              (lower-delta-xc (edge-weight edge)))
          (insert-or-decrease-key q x-node (+ (gethash x-node h) lower-delta-xc))))

      ;; Main processing: loop until no more UUCEs
      (let ((continue t))
        (loop while continue do
          ;; PHASE 1: Back-propagate from C
          (multiple-value-bind (phase1-ok phase1-conflict)
              (phase1 stnu c q glo loc upper-delta-c uc-stack)
            (if (not phase1-ok)
              (return-from back-propagate (values nil phase1-conflict))))
          ;; Recurse on all unstarted UC edges discovered in Phase 1
          (if (> (hash-table-count (local-struct-uuce loc)) 0)
              (progn
                (loop for (ex x) being the hash-keys of (local-struct-uuce loc)
                      do (multiple-value-bind (ok conf)
                               (back-propagate stnu ex glo uc-stack)
                             (if (not ok)
                               (return-from back-propagate (values nil conf)))))
                ;; Prepare for next pass: insert new roots, clear loc
                (setf q (make-priority-queue-with-status))
                (loop for (ex x) being the hash-keys of (local-struct-uuce loc)
                      do (insert-or-decrease-key q x
                           (+ (gethash x (local-struct-dist loc)) (gethash x h)))
                         (setf (gethash x (local-struct-dist loc)) most-positive-fixnum))
                (clrhash (local-struct-uuce loc)))
              (setf continue nil))))

      ;; Short CC-loop check: if present, forward-propagate to check for negative cycles
      (when (local-struct-cc-loop loc)
        (multiple-value-bind (not-dc forward-conflict)
            (forward-propagate-non-dc stnu c upper-delta-c (local-struct-dist loc) h)
          (when not-dc
            (return-from back-propagate (values nil forward-conflict)))))

      ;; Update edges based on the ULP rule
      (let ((has-edges nil))
        (loop for x in (get-all-nodes stnu :except-node c)
              do (let ((lower-delta-xc (gethash x (local-struct-dist loc))))
                   (when (and (<= upper-delta-c lower-delta-xc)
                              (< lower-delta-xc most-positive-fixnum))
                     (let* ((new-edge-weight (- lower-delta-xc y))
                            (existing-edge (get-edge stnu x a :ordinary)))
                       (if existing-edge
                           (update-edge-weight stnu existing-edge new-edge-weight)
                           (progn
                             (stnu--add-edge stnu x a new-edge-weight :ordinary)))
                       (setf has-edges t)))))
        (when has-edges
          (multiple-value-bind (pf-ok pf-conflict)
              (update-potential-function stnu a h)
            ; (print-single-obj (global-struct-pf glo))
            ; (print-single-obj h)
            (if (not pf-ok)
              (return-from back-propagate (values nil pf-conflict))))))

      ;; Finished processing: mark as done and return success
      (setf (gethash e st) :done)
      (values t nil))))
