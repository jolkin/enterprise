(uiop:define-package #:opsat-v3/search/depth-first
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/search/tree
          #:opsat-v3/search/defs
          #:opsat-v3/search/splits
          #:opsat-v3/search/utils
          #:opsat-v3/state-space/defs)
  (:import-from #:odo))

(in-package #:opsat-v3/search/depth-first)

(setup-logger)

(defsection @opsat-v3/search/depth-first (:title "Depth first search")
  (depth-first class))

(defsection @opsat-v3-dev/search/depth-first (:title "Depth first search")
  "Depth first search!"
  (depth-first-searcher class)
  (dfs-next-solution function))

(defclass depth-first (search-options)
  ()
  (:documentation "Options structure for depth first search."))

(defstruct (depth-first-searcher (:include searcher-base)
                                 (:conc-name dfs/)
                                 (:constructor %make-depth-first-searcher))
  (tree
   nil
   :type search-tree)
  (num-consistency-called
   0
   :type number)
  (total-consistency-time
   0
   :type number))

(defmethod increment-num-nodes-expanded! ((searcher depth-first-searcher))
  (setf (dfs/num-nodes-expanded searcher)
        (+ (dfs/num-nodes-expanded searcher) 1)))

(defmethod increment-num-consistency-called! ((searcher depth-first-searcher))
  (setf (dfs/num-consistency-called searcher)
        (+ (dfs/num-consistency-called searcher) 1)))

(defmethod increase-total-consistency-time ((searcher depth-first-searcher) new-time)
  (setf (dfs/total-consistency-time searcher)
        (+ (dfs/total-consistency-time searcher) new-time)))


(defmethod make-searcher-from-options
    ((options depth-first)
     root-item
     &key
       output-variable-indices
       (consistency-check-with-optimization nil)
       (consistency-checker (constantly t))
       (model-modification-callback (constantly t)))
  (let ((node (make-search-node :id 0
                                :item root-item
                                :parent 0))
        (output-variable-flags (make-array
                                (state-space/number-of-variables root-item)
                                :element-type 'bit
                                :initial-element (if output-variable-indices
                                                     0 1)))
        (output-variables-provided nil))
    (when output-variable-indices
      (setf output-variables-provided t)
      (dolist (i output-variable-indices)
        (setf (aref output-variable-flags i) 1)))

    (%make-depth-first-searcher
     :tree (make-search-tree
            :last-id 0
            :queue (list node))
     :output-variables-provided output-variables-provided
     :output-variable-flags output-variable-flags
     :split-on-constraints-p (options/split-on-constraints-p options)
     :consistency-check-with-optimization consistency-check-with-optimization
     :consistent-check-callback consistency-checker
     :model-modification-callback model-modification-callback)))

(defun call-split-cb (dfs parent-node variable type)
  (declare (ignore dfs parent-node))
  (log-debug "Splitting on ~S by ~S" (odo:name variable) type))

(defun dfs-next-solution (dfs &key (drop-state-p-fun (constantly nil)))
  (let ((start-time (get-internal-real-time)))
  (loop
     :with tree := (dfs/tree dfs)
     :for current-node := (pop (search-tree/queue tree))
     :while current-node
     :for current-ss := (search-node/item current-node)
     :for new-data-result := (state-space/process-new-data! current-ss)
     :for propagation-wipeout-p := (when new-data-result
                                     (nth-value 1 (propagate! current-ss)))
     ;; If the new data we've added since last seeing this node causes a
     ;; wipeout, just drop it and move on to the next one.
     :unless (or propagation-wipeout-p
                 (funcall drop-state-p-fun current-ss))
     ;; check if this is a full solution. If so, return it.
     :when (output-variables-assigned-p dfs current-ss)
     :do
     ;; This is a full solution, first make sure the external consistency
     ;; checker says it's good
        (let ((copy-current-ss (copy-state-space current-ss))
              (consistency-start (get-internal-real-time)))
       (multiple-value-bind (consistentp obj-value)
           (call-consistency-check-cb dfs copy-current-ss)
         (increment-num-consistency-called! dfs)
         (increase-total-consistency-time dfs (- (get-internal-real-time) consistency-start))
         ;;(format t "execution has taken: ~S~%" (float (/ (- (get-internal-real-time) start-time) internal-time-units-per-second)))
         ;;(format t "consistency check took ~S~%" (/ (float (- (get-internal-real-time) consistency-start)) internal-time-units-per-second))
         ;;(break "check consistent time")
         (when consistentp
           ;; Now check if the user wants to modify the problem on us.
           (format t "consistency: ~S times, ~S avg runtime ~% Total nodes expanded: ~S~%"
                   (dfs/num-consistency-called dfs)
                   (/ (float (dfs/total-consistency-time dfs)) (* internal-time-units-per-second (dfs/num-consistency-called dfs)))
                   (dfs/num-nodes-expanded dfs))
           (setf (dfs/num-consistency-called dfs) 0)
           (setf (dfs/total-consistency-time dfs) 0)
           (setf (dfs/num-nodes-expanded dfs) 0)
           (call-model-modification-cb dfs current-node (or obj-value
                                                            (eval-lb current-ss))))
           ;;(break "check expansion"))
         (if (or (state-space-is-dirty current-node)
                 (state-space-is-dirty (make-search-node
                                        :item copy-current-ss)))
             ;; Welp, user changed the model. Requeue and try again.

             (push current-node (search-tree/queue tree))
             ;; Sweet, nothing changed.

             (when consistentp
               ;;(break "about to return a solution")
               (if obj-value
                   (progn
                     (call-consistency-check-cb dfs current-ss)
                     (unless (funcall drop-state-p-fun current-ss obj-value)
                       (return (values current-node obj-value))))
                   (progn
                     (call-consistency-check-cb dfs current-ss)
                     ;;(break "returning solution")
                     (return (values current-node obj-value))))))))

     :else
       :do
          ;;(when (> (/ (- (get-internal-real-time) start-time) internal-time-units-per-second) 60)
          ;;  (return ))
     (increment-num-nodes-expanded! dfs)
     (let* ((children (auto-split-state dfs current-ss)))
       (dolist (child children)
         ;; propagate!
         (multiple-value-bind (child wipeout-p)
             (propagate! child)
           ;;(break "check expanded node wipeout")
             (unless (or wipeout-p
                         (funcall drop-state-p-fun child))
               (let* ((new-id (incf (search-tree/last-id tree)))
                      (new-node (make-search-node
                                 :item child
                                 :id new-id
                                 :parent (search-node/id current-node))))
                 (push new-node (search-tree/queue tree)))))))
     ;; :when output-variables-assigned-p
     :end
     ;; :unless propagation-wipeout-p
     :end)))

(defmethod searcher-next-solution ((dfs depth-first-searcher))
  (let ((next-node (dfs-next-solution dfs)))
    ;;(unless next-node
      ;;(format t "check consistency ~S times with average runtime of ~S ~%"
     ;;         (dfs/num-consistency-called dfs)
     ;;         (/ (float (dfs/total-consistency-time dfs)) (* internal-time-units-per-second (dfs/num-consistency-called dfs)))))
    (when next-node
      ;;(break "check dfs consistency calls: ~S" (dfs/num-consistency-called dfs))
      ;;(break "returning node")
      (search-node/item next-node))))

(defmethod searcher-optimal-solution ((dfs depth-first-searcher)
                                      &key solution-callback)
  (declare (ignore solution-callback))
  (error "optimal-solution not yet implemented for depth-first search."))
