(in-package :temporal-controllability)

(defun update-potential-function (stnu activation-timepoint h)
  "
  Algorithm 1: Update potential function
  
  After an UC edge is tightened, recompute the potential function starting
  from its activation point to propagate its effect to surrounding nodes that are affected

  Input:
    stnu: A stnu wrapper
    activation-timepoint: Of the tightened/relaxed UC edge
    h: Hash table of the graph before the UC edge relaxation

  Output:
    returns two values
    T, h-prime (new potential table) if no neg cycle detected during the update
    nil, conflict otherwise
  "
  (let ((h-prime (alexandria:copy-hash-table h))
        (q (make-priority-queue-with-status))
        (parent-map (make-hash-table :test 'eq))
        (positive-map (stnu-positive-map stnu)))
    
    (insert-or-decrease-key q activation-timepoint 0)
    (loop until (queue-empty-p q)
          do (multiple-value-bind (v key-v) (extract-min-node q)
               (let ((ordinary-edges (get-edges-ending-at stnu v '(:ordinary)))
                     (lc-edges       (get-edges-ending-at stnu v '(:lc))))

                 (dolist (edge ordinary-edges)
                   (multiple-value-bind (ok conflict)
                       (update-value h h-prime edge q parent-map positive-map)
                     (if (not ok)
                         (return-from update-potential-function (values nil conflict)))))

                 (dolist (edge lc-edges)
                   (multiple-value-bind (ok conflict)
                       (update-value h h-prime edge q parent-map positive-map)
                     (if (not ok)
                         (return-from update-potential-function (values nil conflict))))))))
    (values t h-prime)))
