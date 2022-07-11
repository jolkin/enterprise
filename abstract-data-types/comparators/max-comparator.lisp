
(in-package #:abstract-data-types)

(defclass max-comparator (comparator)
  ())

(defmethod in-order? ((c max-comparator) a b &key &allow-other-keys)
  (> a b))

(defmethod is-equal? ((c max-comparator) a b &key &allow-other-keys)
  (= a b))

(defmethod compare ((c max-comparator) a b &key &allow-other-keys)
  (values (> a b) (= a b)))
