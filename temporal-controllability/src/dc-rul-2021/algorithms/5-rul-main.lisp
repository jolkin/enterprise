(in-package :temporal-controllability)

(defun rul-main (stnu)
  "
  Algorithm 5: Entrypoint

  Input: 
    stnu: A STNU wrapper
  
  Output:
    boolean - T if the STNU is dynamically controllable, NIL otherwise
    temporal-controllability::temporal-conflict - conflict given when the STNU is uncontrollable
  "
  (let* ((glo (make-global-struct))
        (nodes (get-all-nodes stnu))
        (lo-edges (get-lo-edges stnu))
        (all-edges (get-all-edges stnu))
        (positive-map (stnu-positive-map stnu)))
  
  ;; Check static inconsistency on the LO-graph
  ;; LO-graph = all nodes + lower contingent and ordinary edges
  (multiple-value-bind (is-dc potentials-or-conflicts) (bellman-ford-with-conflict-extraction nodes lo-edges positive-map)
    (if is-dc
      ;; STNU is DC, store potentials
      (setf (global-struct-pf glo) potentials-or-conflicts)
      ;; STNU is not DC
      (return-from rul-main (values nil potentials-or-conflicts))))

  ;; Mark each upper contingent edge as processed
  (let ((uc-edges (get-uc-edges stnu)))
    (loop for edge in uc-edges
          do (setf (gethash edge (global-struct-status glo)) :not-yet))
    ;; Process each UC edge
    (loop for edge in uc-edges
      do (multiple-value-bind (is-dc conflicts)
            (back-propagate stnu edge glo)
          (unless is-dc
            (return-from rul-main (values nil conflicts)))))))

  ;; STNU is DC
  (values t nil))