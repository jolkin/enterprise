

(in-package #:clos-utils)


(defclass test2class0 ()
  ())

(defclass test2class1 (test2class0)
  ())

(defclass test2class2 (test2class0)
  ())

(defclass test2class3 (test2class2 test2class1)
  ())

(defmethod test2method1 ((cl test2class0))
  (format t "test2method1 for test2class0~%")
  (call-next-method))

(defmethod test2method1 ((cl test2class1))
  (format t "test2method1 for test2class1~%")
  (call-next-method))

(defmethod test2method1 ((cl test2class2))
  (format t "test2method1 for test2class2~%")
  (call-next-method))

(defmethod test2method1 ((cl test2class3))
  (format t "test2method1 for test2class3~%")
  (call-next-method))
