
(in-package #:abstract-data-types)

(defclass comparator ()
  ())

(defmethod-abstract in-order? ((c comparator) a b &key &allow-other-keys))

(defmethod-abstract is-equal? ((c comparator) a b &key &allow-other-keys))

(defmethod-abstract compare ((c comparator) a b &key &allow-other-keys))

(defmacro compare-cond ((comparator a b &key &allow-other-keys) (&body ordered-body) (&body equal-body) (&body reversed-body))
  "Given a comparator and two elements, executes
   ordered-body if the elements are in order,
   equal-body if the elements are equal, and
   reversed-body if the elements are reversed."
  (let ((in-order (gensym "in-order-"))
        (is-equal (gensym "is-equal-")))
    `(multiple-value-bind (,in-order ,is-equal) (compare ,comparator ,a ,b)
       (cond (,in-order ,@ordered-body)
             (,is-equal ,@equal-body)
             (t ,@reversed-body)))))
