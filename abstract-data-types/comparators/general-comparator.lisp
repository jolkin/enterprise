
(in-package #:abstract-data-types)

(defclass general-comparator (comparator)
  ((orderingp
    :type (or null function)
    :initarg :orderingp
    :reader comparator-orderingp
    :initform nil
    :documentation "The ordering function to use. The ordering must be strict. If A comes before B, A should not equal B. In other words, given two keys A and B (orderingp A B) implies (not (equalityp A B)) and (equalityp A B) implies (not (orderingp A B)).")
   (equalityp
    :type (or null function)
    :initarg :equalityp
    :reader comparator-equalityp
    :initform nil
    :documentation "The equality function to use.")
   (comparep
    :type (or null function)
    :initarg :comparep
    :reader comparator-comparep
    :initform nil
    :documentation "The comparator function to use. The function must return two values. The first value must be the same value returned by function orderingp. The second value must be the same value returned by function equalityp")))

(defun make-general-comparator (&rest rest &key &allow-other-keys)
  (apply 'make-instance 'general-comparator rest))

(defmethod initialize-instance :after ((c general-comparator) &key &allow-other-keys)
  (with-slots (orderingp equalityp comparep) c
    (let ((ordering-func? (functionp orderingp))
          (equality-func? (functionp equalityp))
          (compare-func? (functionp comparep)))
      (cond ((and ordering-func? equality-func?)
             (setf comparep (lambda (a b) (values (funcall orderingp a b) (funcall equalityp a b)))))
            (compare-func?
             (unless ordering-func?
               (setf orderingp (lambda (a b)
                                 (multiple-value-bind (in-order) (funcall comparep a b) in-order))))
             (unless equality-func?
               (setf equalityp (lambda (a b)
                                 (multiple-value-bind (in-order is-equal) (funcall comparep a b)
                                   (declare (ignore in-order)) is-equal)))))
            (t (error "A comparator must be created with either: 1. an ordering and equality function or 2. a compare function."))))))

(defmethod in-order? ((c general-comparator) a b &key &allow-other-keys)
  (funcall (comparator-orderingp c) a b))

(defmethod is-equal? ((c general-comparator) a b &key &allow-other-keys)
  (funcall (comparator-equalityp c) a b))

(defmethod compare ((c general-comparator) a b &key &allow-other-keys)
  (funcall (comparator-comparep c) a b))
