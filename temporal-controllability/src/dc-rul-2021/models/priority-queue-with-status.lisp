(in-package :temporal-controllability)

;;; ----------------------------------------------------------------------
;;; Constants
;;; ----------------------------------------------------------------------

(defparameter +state-not-yet-in-q+ :not-yet-in-q) ;; Not yet in queue
(defparameter +state-in-q+         :in-q) ;; In queue
(defparameter +state-processed+    :processed) ;; Processed

;;; ----------------------------------------------------------------------
;;; Class
;;; ----------------------------------------------------------------------

(defclass priority-queue-with-status ()
    
  ((heap
    :initform (make-instance 'queues:priority-queue :compare #'(lambda (a b) (< (car a) (car b))))
    :accessor priority-queue-heap
    :documentation "queue storing (priority, node)")

   (priority-by-node
    :initform (make-hash-table :test 'equal)
    :accessor priority-queue-priority-by-node
    :documentation "node → priority")

   (processed-nodes
    :initform (make-hash-table :test 'equal)
    :accessor priority-queue-processed-nodes
    :documentation "set of processed nodes"))
  
  (:documentation "A priority queue with processing status for distance graph nodes"))

;;; ----------------------------------------------------------------------
;;; Public
;;; ----------------------------------------------------------------------

(defun make-priority-queue-with-status ()
  "Return a new priority queue with status tracking."
  (make-instance 'priority-queue-with-status))

(defun priority-queue-with-status-p (obj)
  "Return obj if it's a priority-queue-with-status, else NIL."
  (typep obj 'priority-queue-with-status))

(defun insert-or-decrease-key (queue node new-priority)
  "Insert node if new, or decrease its priority if node exists and new priority is lower. Return T if inserted/updated."
  (let ((processed (priority-queue-processed-nodes queue))
        (priority-by-node (priority-queue-priority-by-node queue))
        (heap (priority-queue-heap queue)))
    (cond
      ((gethash node processed)
       nil)
      (t
       (let ((stored (gethash node priority-by-node)))
         (when (or (null stored) (< new-priority stored))
           (setf (gethash node priority-by-node) new-priority)
           (qpush heap (cons new-priority node))
           t))))))

(defun extract-min-node (queue)
  "Extract and return (node, priority) of lowest priority. Return NIL if empty."
  (let ((heap (priority-queue-heap queue))
        (priority-by-node (priority-queue-priority-by-node queue))
        (processed (priority-queue-processed-nodes queue)))
    (loop
      for elem = (qpop heap)
      while elem
      do (destructuring-bind (priority . node) elem
            (let ((stored (gethash node priority-by-node)))
              (when (and stored (= priority stored))
                (remhash node priority-by-node)
                (setf (gethash node processed) t)
                (return (values node priority))))))))

(defun queue-empty-p (queue)
  "Return T if queue is empty, else NIL."
  (zerop (hash-table-count (priority-queue-priority-by-node queue))))

(defun node-state (queue node)
  "Return state of node: in queue, processed, or not yet in queue."
  (let* ((priority-by-node (priority-queue-priority-by-node queue))
        (processed (priority-queue-processed-nodes queue))
        (is-in-queue (gethash node priority-by-node))
        (is-processed (gethash node processed)))

    (cond (is-in-queue  +state-in-q+)
          (is-processed +state-processed+)
          (t            +state-not-yet-in-q+))))

(defun clear-queue (queue)
  "Clear queue and return it."
  (qclear (priority-queue-heap queue))
  (clrhash (priority-queue-priority-by-node queue))
  (clrhash (priority-queue-processed-nodes queue))
  queue)
