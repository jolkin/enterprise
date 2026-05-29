;;;; Copyright (c) 2014 Massachusetts Institute of Technology

;;;; This software may not be redistributed, and can only be retained and used
;;;; with the explicit written consent of the author, subject to the following
;;;; conditions:

;;;; The above copyright notice and this permission notice shall be included in
;;;; all copies or substantial portions of the Software.

;;;; This software may only be used for non-commercial, non-profit, research
;;;; activities.

;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESSED
;;;; OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;;; DEALINGS IN THE SOFTWARE.

;;;; Authors:
;;;;   David Wang

(in-package #:abstract-data-types)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; LINKED-LIST
;; A doubly-linked-list.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass dll-node ()
  ((element
    :type t
    :initform nil
    :initarg :element
    :accessor dll-node-element
    :documentation "The element.")
   (previous
    :type (or null dll-node)
    :initform nil
    :initarg :previous
    :accessor dll-node-previous
    :documentation "Pointer to the previous node.")
   (next
    :type (or null dll-node)
    :initform nil
    :initarg :next
    :accessor dll-node-next
    :documentation "Pointer to the next node.")))

(defclass doubly-linked-list (adt-list)
  ((first
    :type (or null dll-node)
    :initform nil
    :initarg :first
    :accessor dll-first
    :documentation "Pointer to the first node in the linked list.")
   (last
    :type (or null dll-node)
    :initform nil
    :initarg :last
    :accessor dll-last
    :documentation "Pointer to the last node in the linked list.")
   (length
    :type integer
    :initform 0
    :initarg :length
    :accessor dll-length
    :documentation "This is the length of the list.")))

(defmethod initialize-instance :after ((list doubly-linked-list) &key (initial-contents '()))
  (with-slots (first last length) list
    (setf first (make-instance 'dll-node :element 'first :next nil :previous nil))
    (setf last (make-instance 'dll-node :element 'last :next nil :previous first))
    (setf (dll-node-next first) last)
    (setf length 0)
    ;; If there are initial contents, then initialize the doubly-linked-list
    (if initial-contents
        (coll-add-all! list initial-contents))))

(defun make-doubly-linked-list (&rest rest &key (initial-contents '()))
  "Make a smart-list.
   INITIAL-CONTENTS is a list with which to initialize the smart-list.
   If COPY is t, a copy of INITIAL-CONTENTS is used.
   If COPY is nil, INITIAL-CONTENTS is used directly in the smart-list data structure
     and should not be modified without using the smart-list abstraction."
  (declare (ignore initial-contents))
  (apply #'make-instance 'doubly-linked-list rest))

(defmacro dodll ((list node-var index-var &optional (from-end nil)) &rest rest)
  "Executes REST for each element in a doubly linked list."
  `(block nil
     (if ,from-end
         ;; traverse the list backward
         (let ((,node-var (dll-last ,list)))
           (dotimes (,index-var (dll-length ,list))
             (setf ,node-var (dll-node-previous ,node-var))
             ,@rest))
         ;; traverse the list forward
         (let ((,node-var (dll-first ,list)))
           (dotimes (,index-var (dll-length ,list))
             (setf ,node-var (dll-node-next ,node-var))
             ,@rest)))))

(defmethod-alias dll-copy coll-copy ((list doubly-linked-list) &key &allow-other-keys)
  "Returns a copy of this LIST."
  (let ((list-copy (make-doubly-linked-list)))
    (dodll (list node index)
           (dll-add! list-copy (dll-node-element node)))
    list-copy))

(defmethod-alias dll-add! coll-add! ((list doubly-linked-list) (element t) &key &allow-other-keys)
  "Appends the ELEMENT to the end of the LIST.
   Returns the modified LIST."
  (let ((new-node (make-instance 'dll-node
                                 :element element
                                 :previous (dll-node-previous (dll-last list))
                                 :next (dll-last list))))
    (setf (dll-node-next (dll-node-previous new-node)) new-node)
    (setf (dll-node-previous (dll-last list)) new-node)
    (incf (dll-length list))
    list))

(declaim (inline dll-add-node!))
(defmethod-alias dll-add-node! coll-add! ((list doubly-linked-list) (new-node dll-node) &key (at-end t) &allow-other-keys)
  "Appends the NODE to the end of the LIST.
   Returns the modified LIST."
  (if at-end
      (progn
        (setf (dll-node-previous new-node) (dll-node-previous (dll-last list)))
        (setf (dll-node-next new-node) (dll-last list))
        (setf (dll-node-next (dll-node-previous new-node)) new-node)
        (setf (dll-node-previous (dll-last list)) new-node))
      (progn
        (setf (dll-node-next new-node) (dll-node-next (dll-first list)))
        (setf (dll-node-previous new-node) (dll-first list))
        (setf (dll-node-previous (dll-node-next new-node)) new-node)
        (setf (dll-node-next (dll-first list)) new-node)))
  (incf (dll-length list))
  list)

(declaim (inline dll-get-node))
(defun dll-get-node (list index &key (ignore-index-error nil) (default nil) &allow-other-keys)
  "Returns the dll-node object at INDEX in LIST.
   Throws INDEX-OUT-OF-BOUNDS condition if (INDEX<0||INDEX>=size)."
  (if (or (< index 0) (>= index (dll-length list)))
      (if ignore-index-error default (error 'index-out-of-bounds))
      ;; for efficiency, we decide whether to traverse the list forward or backward
      (if (< index (/ (dll-length list) 2))
          ;; traverse the list forward
          (let ((curr-node (dll-first list)))
            (dotimes (i (+ index 1))
              (setf curr-node (dll-node-next curr-node)))
            curr-node)
          ;; traverse the list backward
          (let ((curr-node (dll-last list)))
            (dotimes (i (- (dll-length list) index))
              (setf curr-node (dll-node-previous curr-node)))
            curr-node))))

(defmethod-alias dll-get coll-get ((list doubly-linked-list) (index integer) &key (ignore-index-error nil) (default nil) &allow-other-keys)
  "Returns two values.
   The first value is the element at the specified INDEX in the LIST.
   The second value is the node at that index.
   When (INDEX<0||INDEX>=size), an INDEX-OUT-OF-BOUNDS condition will be thrown
   if IGNORE-INDEX-ERROR is nil (default), otherwise (DEFAULT nil) will be returned."
  (let ((node (dll-get-node list index :ignore-index-error ignore-index-error :default nil)))
    (if node
        (values (dll-node-element node) node)
        (values default nil))))

(defmethod-alias dll-set! coll-set! ((list doubly-linked-list) (index integer) (element t) &key (ignore-index-error nil) (default nil) &allow-other-keys)
  "Replaces the element at INDEX in the LIST with ELEMENT.
   Returns the original element.
   When (INDEX<0||INDEX>=size), an INDEX-OUT-OF-BOUNDS condition will be thrown
   if IGNORE-INDEX-ERROR is nil (default), otherwise no replacement will be done
   and DEFAULT will be returned."
  (let ((curr-node (dll-get-node list index :ignore-index-error ignore-index-error :default nil))
        orig-element)
    (if curr-node
        (progn
          (setf orig-element (dll-node-element curr-node))
          (setf (dll-node-element curr-node) element)
          orig-element)
        default)))

(defmethod-alias dll-insert! coll-insert! ((list doubly-linked-list) (index integer) (element t) &key (ignore-index-error nil) &allow-other-keys)
  "Inserts the ELEMENT at the INDEX in the LIST.
   Shifts elements currently at the index and any subsequent
   elements to the right (adds one to their indices).
   When (INDEX<0||INDEX>size), an INDEX-OUT-OF-BOUNDS condition will be thrown
   if IGNORE-INDEX-ERROR is nil (default), otherwise no insertion will be done.
   Return value is undefined."
  (if (or (< index 0) (> index (dll-length list)))
      (if ignore-index-error
          (return-from dll-insert!)
          (error 'index-out-of-bounds)))
  (let* ((curr-node (dll-get-node list index :ignore-index-error t :default nil))
         new-node)
    (cond (;; insert before an existing node
           curr-node
           (setf new-node (make-instance 'dll-node
                                         :element element
                                         :previous (dll-node-previous curr-node)
                                         :next curr-node))
           (setf (dll-node-previous curr-node) new-node)
           (setf (dll-node-next (dll-node-previous new-node)) new-node)
           (incf (dll-length list)))
          (;; insert when the index is equal to the length
           (= index (dll-length list))
           (dll-add! list element)))))

(declaim (inline dll-remove-node!))
(defmethod-alias dll-remove-node! coll-remove! ((list doubly-linked-list) (node dll-node))
  "This is an internal function/method to remove a dll-node object from a doubly-linked-list object.
   This function assumes that NODE is an element of LIST and is not the first or last node."
  ;; To maintain the list invariant, the first and last nodes should never be removed from the doubly-linked-list.
  ;; But, for efficiency, there is no check that prevents this function from removing the first and last nodes.
  (setf (dll-node-next (dll-node-previous node)) (dll-node-next node))
  (setf (dll-node-previous (dll-node-next node)) (dll-node-previous node))
  (decf (dll-length list)))

(defmethod-alias dll-remove! coll-remove! ((list doubly-linked-list) (element t) &key (from-end nil) &allow-other-keys)
  "Removes the first occurance of ELEMENT from the LIST.
   Returns t if the collection was modified, nil otherwise.
   If FROM-END is t, the last occurence is removed."
  (multiple-value-bind (index node)
      (dll-contains? list element :from-end from-end)
    (when index
      (dll-remove-node! list node))))

(defmethod-alias dll-remove-from! coll-remove-from! ((list doubly-linked-list) (index integer) &key (ignore-index-error nil) (default nil) &allow-other-keys)
  "Removes the element at INDEX from the LIST.
   Returns two values. The first is t if the collection was modified, nil otherwise. The second is the element removed from INDEX.
   When (INDEX<0||INDEX>size), an INDEX-OUT-OF-BOUNDS condition will be thrown
   if IGNORE-INDEX-ERROR is nil (default), otherwise nothing will be removed
   and (nil DEFAULT) will be returned."
  (let ((node (dll-get-node list index :ignore-index-error ignore-index-error :default nil)))
    (if node
        (progn
          (dll-remove-node! list node)
          (values t (dll-node-element node)))
        (values nil default))))

(defmethod-alias dll-clear! coll-clear! ((list doubly-linked-list) &key &allow-other-keys)
  "Clears the LIST of all elements."
  (with-slots (first last length) list
    (setf (dll-node-next first) last)
    (setf (dll-node-previous last) first)
    (setf length 0)))


(defmethod-alias dll-contains? coll-contains? ((list doubly-linked-list) (element t) &key (test #'eql) (from-end nil) &allow-other-keys)
  "Returns two values.
   The first value is the index of the first element found, or nil if no element was found.
   The second value is the corresponding node, or nil if no element was found.
   When FROM-END is nil (default), LIST is searched from first to last.
   When FROM-END is t, LIST is searched from last to first."
  (dodll (list node index from-end)
         (if (funcall test element (dll-node-element node))
             (if from-end
                 (return (values (- (dll-size list) index 1) node))
                 (return (values index node)))))
  (values nil nil))

(defmethod-alias dll-size coll-size ((list doubly-linked-list) &key &allow-other-keys)
  "Returns the size of the LIST."
  (dll-length list))

(defmethod-alias dll-empty? coll-empty? ((list doubly-linked-list) &key &allow-other-keys)
  "Returns t if the LIST contains no elements, nil otherwise."
  (null (first list)))

(defmethod-alias dll-map coll-map ((list doubly-linked-list) (f function) &key (from-end nil) &allow-other-keys)
  "Applies a function F to each element in the list.
   The function is required to take one argument - a list element.
   When FROM-END is nil (default), LIST is mapped from first to last.
   When FROM-END is t, LIST is mapped from last to first."
  (dodll (list node index from-end)
         (funcall f (dll-node-element node)))
  nil)

(defmethod-alias dll-tolist coll-tolist ((list doubly-linked-list) &key (from-end nil) &allow-other-keys)
  "Returns a list. Returns nil if the list is empty.
   When FROM-END is nil (default), the created list has the same order as LIST.
   When FROM-END is t, the created list has the reverse order as LIST."
  (let* ((head (list 'dummy))
         (tail head))
    (dodll (list node index from-end)
           (setf (cdr tail) (cons (dll-node-element node) nil))
           (setf tail (cdr tail)))
    (cdr head)))

(defmethod-alias dll-toarray coll-toarray ((list doubly-linked-list) &key (from-end nil) &allow-other-keys)
  "Returns an array.
   When FROM-END is nil (default), the created array has the same order as LIST.
   When FROM-END is t, the created array has the reverse order as LIST."
  (let ((arr (make-array (dll-length list))))
    (dodll (list node index from-end)
           (setf (aref arr index) (dll-node-element node)))
    arr))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ITERATOR
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass doubly-linked-list-iterator (adt-collection-iterator)
  ((list
    :type (or null doubly-linked-list)
    :initform nil
    :initarg :list
    :accessor dll-it-list
    :documentation "The list being traversed.")
   (current
    :type (or null dll-node)
    :initform nil
    :initarg :current
    :accessor dll-it-current
    :documentation "The current element.")
   (from-end
    :type nil
    :initform nil
    :initarg :from-end
    :accessor dll-it-from-end
    :documentation "Traverse the linked list in the forward (nil) or reverse direction (t).")))

(defmethod-alias make-dll-iterator make-coll-iterator ((list doubly-linked-list) &key (from-end nil) &allow-other-keys)
  "Creates an iterator object that maintains its state over the LIST.
  This method should throw an error if it is not supported.
  When FROM-END is nil (default), the list is iterated from first to last."
  (make-instance
   'doubly-linked-list-iterator
   :current (if from-end
                (dll-node-previous (dll-last list))
                (dll-node-next (dll-first list)))
   :from-end from-end))

(defmethod-alias dll-it-next coll-it-next ((list-iterator doubly-linked-list-iterator) &key &allow-other-keys)
  "Returns the next element in the list used to create the LIST-ITERATOR.
   If there are no more elements, nil is returned.
   This method should throw an error if it is not supported."
  (let* ((current (dll-it-current list-iterator))
         (value (dll-node-element current)))
    (setf (dll-it-current list-iterator)
          (if (dll-it-from-end list-iterator)
              (dll-node-previous current)
              (dll-node-next current)))
    (values value current)))

(defmethod-alias dll-it-hasnext coll-it-hasnext ((list-iterator doubly-linked-list-iterator) &key &allow-other-keys)
  "Returns t if the list used to create the LIST-ITERATOR has another element.
  This method should throw an error if it is not supported."
  (not (eql (dll-it-current list-iterator)
            (if (dll-it-from-end list-iterator)
                (dll-first (dll-it-list list-iterator))
                (dll-last (dll-it-list list-iterator))))))


(check-implementation 'doubly-linked-list)
