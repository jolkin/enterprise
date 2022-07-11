;;;; Authors:
;;;;   David Wang

;; This implementation of Fibonacci Heap is based on the pseudo-code in "Introduction to Algorithms" 2nd edition by Cormen, Leiserson, Rivest, and Stein.

(in-package #:abstract-data-types)

(defparameter *golden-ratio* (/ (+ 1 (sqrt 5)) 2))
(defparameter *minimum-key* :minimum-key)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; FIBONACCI HEAP CLASSES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass fib-node ()
  ((key
    :type t
    :initform nil
    :initarg :key
    :accessor fib-node-key
    :documentation "Any arbitrary object, which will act as the key for this fibonacci node. Must be comparable via the fibonacci heap's ordering predicate.")
   (parent
    :type (or null fib-node)
    :initform nil
    :initarg :parent
    :accessor fib-node-parent
    :documentation "The parent node of this node.")
   (child
    :type (or null fib-node)
    :initform nil
    :initarg :child
    :accessor fib-node-child
    :documentation "One of the child nodes of this node.")
   (left
    :type (or null fib-node)
    :initform nil
    :initarg :left
    :accessor fib-node-left
    :documentation "The left child of this node in a circularly linked list of nodes.")
   (right
    :type (or null fib-node)
    :initform nil
    :initarg :right
    :accessor fib-node-right
    :documentation "The right child of this node in a circularly linked list of nodes.")
   (degree
    :type integer
    :initform 0
    :initarg :degree
    :accessor fib-node-degree
    :documentation "The number of direct children of this node. The number of nodes in the child circularly linked list of nodes.")
   (mark
    :type boolean
    :initform nil
    :initarg :mark
    :accessor fib-node-mark
    :documentation "When true, it indicates that this node has lost a child since the last time it was made the child of another node.")))

(defmethod initialize-instance :after ((node fib-node) &rest initargs &key &allow-other-keys)
  (declare (ignore initargs))
  (setf (slot-value node 'left) node)
  (setf (slot-value node 'right) node))

(defmethod print-object ((node fib-node) stream)
  (print-unreadable-object (node stream :type t)
    (format stream " ~a" (fib-node-key node))))

(defun default-order-predicate (x y)
  (let ((minx? (eq x *minimum-key*))
        (miny? (eq y *minimum-key*)))
    (cond ((and minx? miny?) 0)
          (minx? 1)
          (miny? -1)
          (:otherwise (- y x)))))

(defclass fib-heap ()
  ((min-node
    :type (or null fib-node)
    :initform nil
    :initarg :min-node
    :accessor fib-heap-min-node
    :documentation "The node with the smallest key in the root list of the fibonacci heap.")
   (num-nodes
    :type integer
    :initform 0
    :initarg :num-nodes
    :accessor fib-heap-num-nodes
    :documentation "The numbers of nodes in this fibonacci heap.")
   (order-predicate
    :type function
    :initform #'default-order-predicate
    :initarg :order-predicate
    :accessor fib-heap-order-predicate
    :documentation "Function that, given two element keys, returns a
    negative number if the elements are reversed, zero if the elements
    are equal, and a positive number if the elements are in order.")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; CHILD CIRCULAR LIST METHODS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod merge-circ-list ((primary-node t) (secondary-node t))
  "Returns a node in the circular list created by merging the circular lists of PRIMARY-NODE and SECONDARY-NODE.
   If both PRIMARY-NODE and SECONDARY-NODE are nil, nil is returned.
   If PRIMARY-NODE is nil, the SECONDARY-NODE is returned.
   If SECONDARY-NODE is nil, the PRIMARY-NODE is returned.
   If both nodes exists, the lists are merged and the PRIMARY-NODE is returned as the handle."
  (assert (or (null primary-node) (typep primary-node 'fib-node)))
  (assert (or (null secondary-node) (typep secondary-node 'fib-node)))
  (cond ((and (null primary-node) (null secondary-node))
         nil)
        ((null primary-node)
         secondary-node)
        ((null secondary-node)
         primary-node)
        (:otherwise
         (let ((right-primary (fib-node-right primary-node))
               (right-secondary (fib-node-right secondary-node)))
           (setf (fib-node-left right-primary) secondary-node)
           (setf (fib-node-left right-secondary) primary-node)
           (setf (fib-node-right secondary-node) right-primary)
           (setf (fib-node-right primary-node) right-secondary)
           primary-node))))

(defmacro do-circ-list-no-copy ((curr-node node) &body body)
  "Loops over the a circular list starting at node NODE.
   Associates the symbol CURR-NODE with each node in
   the circular list before calling BODY."
  ;; loop assuming there is no modification to the right pointers
  `(let ((,curr-node ,node))
     (when ,curr-node
       (loop do
            (progn ,@body)
          while (not (eq (fib-node-right ,curr-node) ,node))
          do (setf ,curr-node (fib-node-right ,curr-node))))))

(defmacro do-circ-list ((curr-node node &key (copy t)) &body body)
  "Loops over the a circular list starting at node NODE.
   Associates the symbol CURR-NODE with each node in
   the circular list before calling BODY."
  (let ((circ-list-copy (gensym "circ-list-copy-")))
    `(if ,copy
         ;; loop using a copy of the circular list
         (let ((,circ-list-copy (list)))
           (do-circ-list-no-copy (,curr-node ,node) (push ,curr-node ,circ-list-copy))
           (mapcar (lambda (,curr-node) ,@body) ,circ-list-copy))
         ;; loop assuming there is no modification to the right pointers
         (do-circ-list-no-copy (,curr-node ,node) ,@body))))

(defmethod add-node-to-circ-list ((list-node fib-node) (new-node fib-node))
  "Adds NEW-NODE to the circular list that includes NODE.
   Specifically, adds NEW-NODE to the right of NODE
   Returns NODE."
  ;; (format t "list-node: ~a <- ~a -> ~a ~%"
  ;;         (fib-node-left list-node)
  ;;         list-node
  ;;         (fib-node-right list-node)  )
  ;; (format t "new-node: ~a <- ~a -> ~a ~%"
  ;;         (fib-node-left new-node)
  ;;         new-node
  ;;         (fib-node-right new-node)  )

  (setf (fib-node-left new-node) list-node)
  (setf (fib-node-right new-node) (fib-node-right list-node))
  (setf (fib-node-left (fib-node-right list-node)) new-node)
  (setf (fib-node-right list-node) new-node)
  list-node)

(defmethod remove-node-from-circ-list ((node fib-node) &key (reset-list-pointers t))
  "Removes NODE from the circular list and returns it.
   When RESET-LIST-POINTERS is t, the left and right pointers of NODE are set to NIL."
  ;; (format t "remove-node-from-circ-list: node:~a~%" node)
  (setf (fib-node-right (fib-node-left node)) (fib-node-right node))
  (setf (fib-node-left (fib-node-right node)) (fib-node-left node))
  (when reset-list-pointers
    (setf (fib-node-left node) nil)
    (setf (fib-node-right node) nil))

  node)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; FIBONACCI HEAP METHODS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (inline degree-upper-bound))
(defun degree-upper-bound (n)
  (floor (log n *golden-ratio*)))

(defmethod eval-order-predicate ((order function) (node1 fib-node) (node2 fib-node))
  (> (funcall order (fib-node-key node1) (fib-node-key node2)) 0))

(defmethod fib-heap-insert ((heap fib-heap) (key t))
  (let ((node (make-instance 'fib-node :key key)))
    (with-slots (min-node num-nodes order-predicate) heap
      ;; add node to the root list of the heap.
      (if (null min-node)
          (setf min-node node)
          (merge-circ-list min-node node))
      ;; update the min-node as needed
      (if (or (null min-node) (eval-order-predicate order-predicate node min-node))
          (setf min-node node))
      ;; increment the number of nodes in the heap
      (incf num-nodes))
    ;; return the node
    node))

(defmethod fib-heap-union ((heap1 fib-heap) (heap2 fib-heap)
                           &key (order-predicate (fib-heap-order-predicate heap1)) &allow-other-keys)
  ;; create a new fib heap
  (let ((heap (make-instance 'fib-heap :order-predicate order-predicate)))
    (with-slots ((min-node1 min-node) (num-nodes1 num-nodes)) heap1
      (with-slots ((min-node2 min-node) (num-nodes2 num-nodes)) heap2
        (with-slots (min-node num-nodes) heap
          ;; min[H] <- min[H1]
          (setf min-node min-node1)
          ;; concatenate the root list of heap2 with root list of heap
          (merge-circ-list min-node1 min-node2)
          ;; use min[H2] if min[H1] doesn't exist or if min[H2] exists and is less than min[H1].
          (if (or (null min-node1)
                  (and min-node2 (eval-order-predicate order-predicate min-node2 min-node1)))
              (setf min-node min-node2))
          ;; add up the numbers of nodes in the new heap
          (setf num-nodes (+ num-nodes1 num-nodes2)))))
    heap))

(defmethod fib-heap-extract-min ((heap fib-heap))
  ;; (format t "fib-heap-extract-min: ~a~%" heap)
  (let ((z (fib-heap-min-node heap)))
    (when z
      ;; set the parent of x to nil
      (do-circ-list (x (fib-node-child z))
        (setf (fib-node-parent x) nil))
      ;; add each child x of z to the root list of H
      (merge-circ-list z (fib-node-child z))
      ;; remove z from the root list of H
      (remove-node-from-circ-list z :reset-list-pointers nil)
      ;; find the new minimum node
      (if (eq z (fib-node-right z))
          (setf (fib-heap-min-node heap) nil)
          (progn (setf (fib-heap-min-node heap) (fib-node-right z))
                 (consolidate heap)))
      ;; decrement the number of nodes in the heap
      (decf (fib-heap-num-nodes heap)))
    z))

(defmethod consolidate ((heap fib-heap))
  (with-slots (min-node num-nodes order-predicate) heap
    (let ((a (make-array (+ 1 (degree-upper-bound num-nodes)) :initial-element nil)))
      (do-circ-list (w min-node)
        (let* ((x w)
               (d (fib-node-degree x))
               y)
          (loop while (aref a d) do
               (setf y (aref a d))
             ;; if key[x] > key[y]
               (if (eval-order-predicate order-predicate y x)
                   ;; exchange x and y
                   (rotatef x y))
               (fib-heap-link heap y x)
               (setf (aref a d) nil)
               (incf d))
          (setf (aref a d) x)))
      ;; min[H] <- NIL
      (setf min-node nil)
      (loop for ai across a
         ;; do if A[i] != NIL
         when ai
         do
           ;; add A[i] to the root list of H
           (if (null min-node)
               (setf min-node ai)
               (add-node-to-circ-list min-node ai))
           ;;
           (if (or (null min-node)
                   (eval-order-predicate order-predicate ai min-node))
               (setf min-node ai))))))

(defmethod fib-heap-link ((heap fib-heap) (y fib-node) (x fib-node))
  ;; remove y from the root list of H
  ;;(format t "fib-heap-link y:~a x:~a ~%" y x)
  (remove-node-from-circ-list y :reset-list-pointers t)
  ;; make y a child of x, incrementing degree[x]
  (if (fib-node-child x)
      (add-node-to-circ-list x y)
      (progn (setf (fib-node-child x) y)
             (setf (fib-node-left y) y)
             (setf (fib-node-right y) y)))
  (incf (fib-node-degree x))
  ;; mark[y] <- FALSE
  (setf (fib-node-mark y) nil))

(defmethod fib-heap-decrease-key ((heap fib-heap) (x fib-node) (k t))
  "Decreases the key of node X to K."
  (with-slots (min-node order-predicate) heap
    ;; key[x] <- k
    (setf (fib-node-key x) k)
    ;; y <- p[x]
    (let ((y (fib-node-parent x)))
      ;; make cuts
      (when (and y (eval-order-predicate order-predicate x y))
        (cut heap x y)
        (cascading-cut heap y)))
    ;; set the new min-node of heap
    (when (eval-order-predicate order-predicate x min-node)
      (setf min-node x))))

(defmethod cut ((heap fib-heap) (x fib-node) (y fib-node))
  ;; remove x from the child list of y, decrementing degree[y]
  (remove-node-from-circ-list x :reset-list-pointers t)
  (decf (fib-node-degree y))
  ;; add x to the root list of H
  (if (fib-heap-min-node heap)
      (add-node-to-circ-list (fib-heap-min-node heap) x)
      (setf (fib-heap-min-node heap) x))
  ;; p[x] <- NIL
  (setf (fib-node-parent x) nil)
  ;; mark[x] <- FALSE
  (setf (fib-node-mark x) nil))

(defmethod cascading-cut ((heap fib-heap) (y fib-node))
  ;; z <- p[y]
  (let ((z (fib-node-parent y)))
    (when z
      (if (null (fib-node-mark y))
          (setf (fib-node-mark y) t)
          (progn
            (cut heap y z)
            (cascading-cut heap z))))))

(defmethod fib-heap-delete ((heap fib-heap) (x fib-node))
  "Removes node X from fibonacci heap HEAP.
   Assumes no nodes on the heap have key value negative infinity."
  (fib-heap-decrease-key heap x *minimum-key*)
  (fib-heap-extract-min heap))
