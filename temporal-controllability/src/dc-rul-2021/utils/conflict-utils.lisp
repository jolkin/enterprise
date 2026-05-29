(in-package :temporal-controllability)

(defparameter *reconstruction-loop-limit* 100000
  "Max number of times negative cycle reconstruction function can run")

(defun build-cycle-from-parent-map (start parent-map positive-map &key (limit *reconstruction-loop-limit*))
  "Trace a cycle from start using parent-map"
  ; (print-all "in build cycle --- ")
  ; (print-all "start: " start)
  ; (print-all "parent map: ")
  (print-parent-map parent-map)

  (let ((cycle (create-negative-cycle)))
    ;; Step 1: jump inside the cycle (Bellman-Ford trick)
    (let ((cur start))
      (dotimes (i limit)
        (let ((e (gethash cur parent-map)))
          (unless e (return-from build-cycle-from-parent-map cycle))
          (setf cur (edge-source e))))

      ;; Step 2: walk once around the cycle to collect edges
      (let ((edges '())
            (begin cur))
        (loop
          (let ((e (gethash cur parent-map)))
            (unless e (return)) ;; broken chain
            (push e edges)
            (setf cur (edge-source e))
            (when (eq cur begin) (return))))
        (setf edges (nreverse edges))

        ;; Step 3: map edges to constraints and dedupe
        (let ((seen (make-hash-table :test #'eq)))
          (dolist (edge edges)
            (dolist (c (gethash edge positive-map))
              (unless (gethash c seen)
                (setf (gethash c seen) t)
                (add-constraint-to-cycle cycle c))))))
      cycle)))

(defun build-cycle-from-edges (edges positive-map)
  "Get the cycle from edges as-is"
  (let ((cycle (create-negative-cycle)))
    (dolist (edge edges)
      (dolist (c (gethash edge positive-map))
        (when c
            (add-constraint-to-cycle cycle c))))
    cycle))