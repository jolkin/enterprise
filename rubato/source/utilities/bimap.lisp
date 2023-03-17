(in-package #:rubato/utilities)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; BIDIRECTIONAL (BIJECTIVE) MAPPING
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass bimap ()
  ((test :accessor bimap/test
         :initarg :test
         :initform (error "Must specify :test.")
         :type function)
   (forward-ht :accessor bimap/forward-ht
               :type hash-table)
   (backward-ht :accessor bimap/backward-ht
                :type hash-table)))

(defmethod initialize-instance :after ((bimap bimap) &key)
  (with-slots (test forward-ht backward-ht) bimap
    (setf forward-ht (make-hash-table :test test))
    (setf backward-ht (make-hash-table :test test))))

(defmethod print-object ((bimap bimap) stream)
  (fresh-line stream)
  (princ "#<" stream)
  (princ 'bimap stream)
  (iter (for (k v) in-hashtable (bimap/forward-ht bimap))
        (format stream "~%  ~s <=> ~s" k v))
  (princ ">" stream)
  (fresh-line stream))

(defun ht/present-p (key hash-table)
  (multiple-value-bind (value present-p)
      (gethash key hash-table)
    (declare (ignore value))
    present-p))

(defmethod bimap/has-key ((bimap bimap) key)
  (ht/present-p key (bimap/forward-ht bimap)))

(defmethod bimap/has-value ((bimap bimap) value)
  (ht/present-p value (bimap/backward-ht bimap)))

(defmethod bimap/map-forward ((bimap bimap) key)
  (gethash key (bimap/forward-ht bimap)))

(defmethod bimap/map-backward ((bimap bimap) value)
  (gethash value (bimap/backward-ht bimap)))

(defmethod bimap/add-mapping! ((bimap bimap)
                               &key (key nil key-supplied-p)
                                 (value nil value-supplied-p))
  (assert (and key-supplied-p
               value-supplied-p))
  (assert (not (bimap/has-key bimap key)))
  (assert (not (bimap/has-value bimap value)))
  (with-slots (forward-ht backward-ht) bimap
    (setf (gethash key forward-ht) value)
    (setf (gethash value backward-ht) key)
    (values key value)))

(defmethod bimap/remove-mapping! ((bimap bimap)
                                  &key (key nil key-supplied-p)
                                    (value nil value-supplied-p))
  (assert (or key-supplied-p
              value-supplied-p))
  (with-slots (test forward-ht backward-ht) bimap
    (let ((target-key)
          (target-value))
      (cond
        ((and key-supplied-p
              value-supplied-p)
         (assert (funcall test (bimap/map-forward bimap key) value))
         (setf target-key key)
         (setf target-value value))
        (key-supplied-p
         (setf target-key key)
         (setf target-value (gethash key forward-ht)))
        (t
         (setf target-key (gethash value backward-ht))
         (setf target-value value)))
      (remhash target-key forward-ht)
      (remhash target-value backward-ht))))
