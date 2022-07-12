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
   :type search-tree))

(defmethod increment-num-nodes-expanded! ((searcher depth-first-searcher))
  (setf (dfs/num-nodes-expanded searcher)
        (+ (dfs/num-nodes-expanded searcher) 1)))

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
     (let ((copy-current-ss (copy-state-space current-ss)))
       (multiple-value-bind (consistentp obj-value)
           (call-consistency-check-cb dfs copy-current-ss)
         (when consistentp
           ;; Now check if the user wants to modify the problem on us.
           (call-model-modification-cb dfs current-node (or obj-value
                                                            (eval-lb current-ss))))
         (if (or (state-space-is-dirty current-node)
                 (state-space-is-dirty (make-search-node
                                        :item copy-current-ss)))
             ;; Welp, user changed the model. Requeue and try again.
             (push current-node (search-tree/queue tree))
             ;; Sweet, nothing changed.
             (when consistentp
               (if obj-value
                   (progn
                     (call-consistency-check-cb dfs current-ss)
                     (unless (funcall drop-state-p-fun current-ss obj-value)
                       (return (values current-node obj-value))))
                   (progn
                     (call-consistency-check-cb dfs current-ss)
                     (return (values current-node obj-value))))))))

     :else
     :do
     (increment-num-nodes-expanded! dfs)
     (let* ((children (auto-split-state dfs current-ss)))
       (dolist (child children)
         ;; propagate!
         (multiple-value-bind (child wipeout-p)
             (propagate! child)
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
     :end))

(defmethod searcher-next-solution ((dfs depth-first-searcher))
  (let ((next-node (dfs-next-solution dfs)))
    (when next-node
      (search-node/item next-node))))

(defmethod searcher-optimal-solution ((dfs depth-first-searcher)
                                      &key solution-callback)
  (declare (ignore solution-callback))
  (error "optimal-solution not yet implemented for depth-first search."))
