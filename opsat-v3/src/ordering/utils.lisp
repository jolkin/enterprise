(uiop:define-package #:opsat-v3/ordering/utils
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:alexandria
          #:mtk-utils-infinity)
  (:export :*negative-inf*
           :*positive-inf*
           :list-insert-at
           :reverse-map
           :ordered-sort
           :copy-instance))

(in-package #:opsat-v3/ordering/utils)

(setup-logger)

(defsection @opsat-v3-dev/ordering/utils (:title "ordering utils")
  (*positive-inf* parameter)
  (*negative-inf* parameter)
  (reverse-map function)
  (ordered-sort function)
  (list-insert-at function)
  (copy-instance generic-function))

(defparameter *positive-inf* +inf+)

(defparameter *negative-inf* +-inf+)

(defun reverse-map (order)
  (loop :with ro := (make-array (length order))
     :for p :across order
     :for i := 0 :then (1+ i)
     :do (setf (aref ro p) i)
     :finally (return ro)))

(defun ordered-sort (lst order rorder)
  (mapcar (lambda (pos) (aref order pos))
          (sort (mapcar (lambda (idx) (aref rorder idx)) lst)
                #'<)))

(defun list-insert-at (lst index new-value)
  (let ((retval nil))
    (loop for i from 0 to (- (length lst) 1) do
      (when (= i index)
        (push new-value retval))
      (push (nth i lst) retval))
    (when (>= index (length lst))
      (push new-value retval))
    (nreverse retval)))

(defgeneric copy-instance (object &rest initargs &key &allow-other-keys)
  (:documentation "Makes and returns a shallow copy of OBJECT.

  An uninitialized object of the same class as OBJECT is allocated by
  calling ALLOCATE-INSTANCE.  For all slots returned by
  CLASS-SLOTS, the returned object has the
  same slot values and slot-unbound status as OBJECT.

  REINITIALIZE-INSTANCE is called to update the copy with INITARGS.")
  (:method ((object standard-object) &rest initargs &key &allow-other-keys)
    (let* ((class (class-of object))
           (copy (allocate-instance class)))
      (dolist (slot-name (mapcar #'sb-mop:slot-definition-name (sb-mop:class-slots class)))
        (when (slot-boundp object slot-name)
          (setf (slot-value copy slot-name)
            (slot-value object slot-name))))
      (apply #'reinitialize-instance copy initargs))))
