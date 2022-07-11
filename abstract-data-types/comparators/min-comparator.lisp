
(in-package #:abstract-data-types)

(defclass min-comparator (comparator)
  ())

(defmethod in-order? ((c min-comparator) a b &key &allow-other-keys)
  (< a b))

(defmethod is-equal? ((c min-comparator) a b &key &allow-other-keys)
  (= a b))

(defmethod compare ((c min-comparator) a b &key &allow-other-keys)
  (values (< a b) (= a b)))
