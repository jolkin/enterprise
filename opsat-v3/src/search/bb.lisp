(uiop:define-package #:opsat-v3/search/bb
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/search/tree
          #:opsat-v3/search/defs
          #:opsat-v3/search/utils
          #:opsat-v3/conditions
          #:opsat-v3/search/depth-first
          #:opsat-v3/state-space/defs)
  (:import-from #:odo))

(in-package #:opsat-v3/search/bb)

(setup-logger)

(defsection @opsat-v3/search/bb (:title "Branch and bound search")
  (branch-and-bound class))

(defsection @opsat-v3-dev/search/bb (:title "Branch and bound search")
  "branch and bound search!")

(defclass branch-and-bound (depth-first)
  ()
  (:documentation "Options structure for branch and bound search."))

(defstruct (branch-and-bound-searcher (:include depth-first-searcher)
                                      (:conc-name bbs/)
                                      (:constructor
                                       %make-branch-and-bound-searcher))
  (best-bound nil)
  incumbent)

(defmethod increment-num-nodes-expanded! ((searcher branch-and-bound-searcher))
  (setf (bbs/num-nodes-expanded searcher)
        (+ (bbs/num-nodes-expanded searcher) 1)))

(defmethod make-searcher-from-options
    ((options branch-and-bound)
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
    (%make-branch-and-bound-searcher
     :tree (make-search-tree
            :last-id 0
            :queue (list node))
     :output-variables-provided output-variables-provided
     :output-variable-flags output-variable-flags
     :split-on-constraints-p (options/split-on-constraints-p options)
     :consistency-check-with-optimization consistency-check-with-optimization
     :consistent-check-callback consistency-checker
     :model-modification-callback model-modification-callback)))

(defmethod searcher-next-solution ((bbs branch-and-bound-searcher))
  (loop
     :for (current-node obj-value) := (multiple-value-list
                                       (dfs-next-solution bbs
                                                          :drop-state-p-fun
                                                          (lambda (state-space &optional (obj-value nil))
                                                            (not (bound-<-p (or obj-value
                                                                                (eval-lb state-space))
                                                                            (bbs/best-bound bbs))))))
     :while current-node
     :for current-ss := (search-node/item current-node)
     :for current-lb := (or obj-value
                            (eval-objective current-ss))
     :do
     ;; Record the incumbent
     (setf (bbs/incumbent bbs) current-node)
     (setf (bbs/best-bound bbs) current-lb)
     (loop-finish)
     :finally
     (when (bbs/incumbent bbs)
       (state-space/process-new-data! (search-node/item (bbs/incumbent bbs)))
       (return (prog1 (search-node/item (bbs/incumbent bbs))
                 (setf (bbs/incumbent bbs) nil))))))

(defmethod searcher-optimal-solution ((bbs branch-and-bound-searcher)
                                      &key (solution-callback nil))
  (let (incumbent)
    (loop
       :for new-incumbent := (searcher-next-solution bbs)
       :while new-incumbent
       :when solution-callback
       :do
       (funcall solution-callback new-incumbent nil)
       :end
       :do
       (setf incumbent new-incumbent))
    incumbent))
