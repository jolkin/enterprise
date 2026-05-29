(in-package :temporal-controllability/test)
(in-suite :temporal-controllability/dc)

;;; ----------------------------------------------------------------------
;;; Test cases
;;; ----------------------------------------------------------------------

;; Test priority queue
(test test-priority-queue-with-status
  "
  Operations and expected behavior:
  1. Create queue: Start with a new empty priority queue.
  2. Insert nodes: Insert nodes 'A', 'B', 'C' with priorities 10, 5, 7.
     All should be in the queue, and the queue should not be empty.
  3. Decrease priority: Insert 'D' with priority 7, then decrease 'D' to 2.
     Final priority for 'D' should be 2.
  4. Invalid decrease: Try to decrease 'A' to 12; should not update,
     priority remains 10.
  5. Extract in ascending order: Popping from the queue (extract-min-node)
     should produce nodes in order of lowest to highest priority:
     'D' (2), 'B' (5), 'C' (7), 'A' (10).
     Each is marked as processed after extraction.
  6. Clear and reset: Clear the queue; it should now be empty,
     and all node status should reset to not-yet-in-q."
  (let ((pq (tc::make-priority-queue-with-status)))
    (is (tc::queue-empty-p pq))
    (tc::insert-or-decrease-key pq 'A 10)
    (tc::insert-or-decrease-key pq 'B 5)
    (tc::insert-or-decrease-key pq 'C 7)
    (is (not (tc::queue-empty-p pq)))
    (is (eql (tc::node-state pq 'A) tc::+state-in-q+))
    (is (eql (tc::node-state pq 'B) tc::+state-in-q+))
    (tc::insert-or-decrease-key pq 'D 7)
    (tc::insert-or-decrease-key pq 'D 2)
    (is (eql (gethash 'D (tc::priority-queue-priority-by-node pq)) 2))
    (tc::insert-or-decrease-key pq 'A 12)
    (is (eql (gethash 'A (tc::priority-queue-priority-by-node pq)) 10))
    (multiple-value-bind (node priority) (tc::extract-min-node pq)
      (is (eql node 'D))
      (is (eql priority 2))
      (is (eql (tc::node-state pq 'D) tc::+state-processed+)))
    (multiple-value-bind (node priority) (tc::extract-min-node pq)
      (is (eql node 'B))
      (is (eql priority 5))
      (is (eql (tc::node-state pq 'B) tc::+state-processed+)))
    (multiple-value-bind (node priority) (tc::extract-min-node pq)
      (is (eql node 'C))
      (is (eql priority 7))
      (is (eql (tc::node-state pq 'C) tc::+state-processed+)))
    (multiple-value-bind (node priority) (tc::extract-min-node pq)
      (is (eql node 'A))
      (is (eql priority 10))
      (is (eql (tc::node-state pq 'A) tc::+state-processed+)))
    (is (tc::queue-empty-p pq))
    (tc::clear-queue pq)
    (is (tc::queue-empty-p pq))
    (is (eql (tc::node-state pq 'A) tc::+state-not-yet-in-q+))
    t))

;; Test stnu wrapper
(test test-stnu-wrapper
  "Test the STNU wrapper functionality"
  (let ((stnu (tc::make-stnu-wrapper (spacecraft-top-timeline-dc-network))))
    ;; Test node utilities
    (let ((nodes (tc::get-all-nodes stnu)))
      (is (member :W nodes :test #'equal))
      (is (member :T nodes :test #'equal))
      (is (member :I nodes :test #'equal))
      (is (member :J nodes :test #'equal)))

    (is (and (not (tc::is-contingent-node stnu :W))
             (tc::is-ordinary-node stnu :W)))
    (is (and (not (tc::is-contingent-node stnu :I))
             (tc::is-ordinary-node stnu :I)))
    (is (and (not (tc::is-contingent-node stnu :J))
             (tc::is-ordinary-node stnu :J)))

    ;; T is both a contingent and ordinary node (this is possible)
    (is (tc::is-contingent-node stnu :T))
    (is (tc::is-ordinary-node stnu :T))

    ;; Test edge utilities
    (let ((ordinary-edges (tc::get-ordinary-edges stnu)))
      (is (= (length ordinary-edges) 4)))

    (let ((lc-edges (tc::get-lc-edges stnu)))
      (is (= (length lc-edges) 1)))

    (let ((uc-edges (tc::get-uc-edges stnu)))
      (is (= (length uc-edges) 1)))

    (let ((lo-edges (tc::get-lo-edges stnu)))
      (is (= (length lo-edges) 5)))

    (let ((bounds (tc::get-contingent-link-bounds stnu :W :T)))
      (is (= (tc::link-bounds-x bounds) 1))
      (is (= (tc::link-bounds-y bounds) 60)))

    (let ((weight (tc::ord-edge-wt stnu :T :I)))
      (is (= weight 90)))

    (let ((weight (tc::ord-edge-wt stnu :I :T)))
      (is (= weight -5)))

    (let ((weight (tc::edge-weight (tc::get-edge stnu :W :T :lc))))
      (is (= weight 1)))

    (let ((weight (tc::edge-weight (tc::get-edge stnu :T :W :uc))))
      (is (= weight -60)))
    t))
