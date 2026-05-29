
(in-package #:abstract-data-types)

(defclass keyed-comparator (comparator)
  ((key
    :type function
    :initarg :key
    :reader comparator-key
    :initform #'identity
    :documentation "The key function. Defaults to `IDENTITY`.")
   (base
    :type (or null comparator)
    :initarg :base
    :reader comparator-base
    :initform nil
    :documentation "The comparator that is keyed.")))

(defun make-keyed-comparator (&rest rest &key &allow-other-keys)
  (apply 'make-instance 'keyed-comparator rest))

(defmethod in-order? ((c keyed-comparator) a b &key &allow-other-keys)
  (with-slots (key base) c
    (in-order? base (funcall key a) (funcall key b))))

(defmethod is-equal? ((c keyed-comparator) a b &key &allow-other-keys)
  (with-slots (key base) c
    (is-equal? base (funcall key a) (funcall key b))))

(defmethod compare ((c keyed-comparator) a b &key &allow-other-keys)
  (with-slots (key base) c
    (compare base (funcall key a) (funcall key b))))
