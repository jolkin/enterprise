(uiop:define-package #:opsat-v3/search/a-star
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/search/tree
          #:opsat-v3/search/defs
          #:opsat-v3/search/splits
          #:opsat-v3/search/utils
          #:opsat-v3/state-space/defs)
  (:import-from #:odo))

(in-package #:opsat-v3/search/a-star)

(setup-logger)

(defsection @opsat-v3/search/a-star (:title "A* search")
  (a-star class))

(defsection @opsat-v3-dev/search/a-star (:title "A* search")
  "A* search."
  (a-star-searcher class))

(defclass a-star (search-options)
  ()
  (:documentation "Options structure for A* search."))

(defstruct (a-star-searcher (:include searcher-base)
                            (:conc-name a-star/)
                            (:constructor %make-a-star-searcher))
  (tree
   nil
   :type search-tree))

(defstruct (a-star-list-queue
            (:conc-name a-star-list-queue/))
  (list
   nil
   :type list))

(defgeneric enqueue! (queue node &key obj-value))

(defmethod enqueue! ((q a-star-list-queue) node &key (obj-value nil))
  (let ((lower-bound (or obj-value
                         (eval-lb (search-node/item node)))))
    (push (cons node lower-bound)
          (a-star-list-queue/list q))
    (setf (a-star-list-queue/list q)
          (stable-sort (a-star-list-queue/list q) #'< :key #'cdr))))

(defgeneric dequeue! (queue))

(defmethod dequeue! ((q a-star-list-queue))
  (car (pop (a-star-list-queue/list q))))

(defmethod increment-num-nodes-expanded! ((searcher a-star-searcher))
  (setf (a-star/num-nodes-expanded searcher)
        (+ (a-star/num-nodes-expanded searcher) 1)))

(defmethod make-searcher-from-options
    ((options a-star)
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
    (%make-a-star-searcher
     :tree (make-search-tree
            :last-id 0
            :queue (make-a-star-list-queue
                    :list (list (cons node most-positive-fixnum))))
     :output-variables-provided output-variables-provided
     :output-variable-flags output-variable-flags
     :split-on-constraints-p (options/split-on-constraints-p options)
     :consistency-check-with-optimization consistency-check-with-optimization
     :consistent-check-callback consistency-checker
     :model-modification-callback model-modification-callback)))

(defun a-star-next-solution (a-star)
  (loop
     :with tree := (a-star/tree a-star)
     :for current-node := (dequeue! (search-tree/queue tree))
     :while current-node
     :for current-ss := (search-node/item current-node)
     :for new-data-result := (or (state-space/process-new-data! current-ss)
                                 (state-space/need-propagation-p current-ss))
     :for propagation-wipeout-p := (when new-data-result
                                     (nth-value 1 (propagate! current-ss)))
     ;; If the new data we've added since last seeing this node causes a
     ;; wipeout, just drop it and move on to the next one.
     :unless propagation-wipeout-p
     ;; Check if this is a full solution. If so, return it.
     :when (output-variables-assigned-p a-star current-ss)
     :do
     ;; This is a full solution, return if final, else make sure the external
     ;; consistency checker says it's good.
     (if (search-node/finalp current-node)
         (return current-node)
         (multiple-value-bind (consistentp obj-value)
             (call-consistency-check-cb a-star current-ss)
           (when consistentp
             ;; Checker says it's good.
             ;; Now check if the user wants to modify the problem on us.
             (call-model-modification-cb a-star current-node (or obj-value
                                                                 (eval-lb current-ss))))
           (if (state-space-is-dirty current-node)
               ;; User changed the model, or conflict has been added as a new constraint.
               ;; Requeue and try again.
               (enqueue! (search-tree/queue tree) current-node)
               ;; nothing changed.
               (when consistentp
                 (if obj-value
                     (progn
                       (setf (search-node/finalp current-node) t)
                       (enqueue! (search-tree/queue tree) current-node :obj-value obj-value))
                     (return current-node))))))

     :else
     :do
     (increment-num-nodes-expanded! a-star)
     (let* ((children (auto-split-state a-star current-ss)))
       (dolist (child children)
         ;; propagate!
         (multiple-value-bind (child wipeout-p)
             (propagate! child)
           (unless wipeout-p
             (let* ((new-id (incf (search-tree/last-id tree)))
                    (new-node (make-search-node
                               :item child
                               :id new-id
                               :parent (search-node/id current-node))))
               (enqueue! (search-tree/queue tree) new-node))))))
     ;; :when output-variables-assigned-p
     :end
     ;; :unless propagation-wipeout-p
     :end))

(defmethod searcher-next-solution ((a-star a-star-searcher))
  (let ((next-node (a-star-next-solution a-star)))
    (when next-node
      (search-node/item next-node))))

(defmethod searcher-optimal-solution ((a-star a-star-searcher) &key solution-callback)
  (declare (ignore solution-callback))
  (searcher-next-solution a-star))
