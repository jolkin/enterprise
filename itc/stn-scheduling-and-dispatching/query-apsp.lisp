(in-package :ITC)

;; Supports queries about apsp

(defun event-pair-tight-bound (start end stn)
  "Get the tight bound for an event pair starting from start and end. Assuming apsp has been run."
  (let* ((event-pair-ht (stn-event-pair-ht stn))
         (event-pair (gethash (list start end) event-pair-ht)))
    (when event-pair
      (get-event-pair-ub event-pair))))

(defun revert-to-itc-stn! (stn)
  "When a itc-stn is used for apsp, the itc-d-edges are kept, and new tighter bounds are added as d-edges. Hence, the itc-stn can be reverted back to the state before apsp is called by removing the d-edges. This step has to be carried out before edges are filtered. The consequences for filtering edges to minimal dispatching form is unclear."
  (check-type stn itc-stn)
  (let ((d-edges nil))
    (loop :for e :in (stn-events stn)
       :do (loop :for d :in (event-successors e)
              :if (eql (type-of d) 'd-edge)
              :do (push d d-edges)))
    (dolist (d d-edges)
      ;; (format t "Removed d-edge: ~A>~A:~A[out], "
      ;;         (d-edge-start d)(d-edge-end d) (d-edge-ub d))
      (remove-d-edge! d))))
