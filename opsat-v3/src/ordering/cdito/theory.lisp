(uiop:define-package #:opsat-v3/ordering/cdito/theory
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/ordering/cdito/utils)
  (:export :make-theory
           :theory-consistent?))

(in-package #:opsat-v3/ordering/cdito/theory)


(setup-logger)

(defsection @opsat-v3-dev/ordering/cdito/theory (:title "ordering theory and subsolvers")
  (theory class)
  (make-theory function)
  (theory-consistent? generic-function))

(defclass theory ()
  ((checking-function
    :initarg :checking-function
    :accessor theory-checking-function)
   (incremental-p
    :initarg :incremental-p
    :accessor theory-incremental-p)
   (order
    :initarg :order
    :accessor theory-order)
   (args
    :initarg :args
    :accessor theory-args)))

(defun make-theory (&key order incremental-p args (checking-function (constantly (values t nil))))
  (make-instance 'theory
                 :checking-function checking-function
                 :incremental-p incremental-p
                 :order order
                 :args args))

(defgeneric theory-consistent? (order obj)
  (:documentation "Check more grounded consistency of a total order.")
  (:method (order obj) (values t nil)))

(defmethod theory-consistent? (order (theories cons))
  (loop
     :for theory :in theories
     :do
     (multiple-value-bind (consistent? conflicts)
         (theory-consistent? order theory)
       (unless consistent? (return (values nil conflicts))))
     :finally (return (values t nil))))

(defmethod theory-consistent? (order (theory theory))
  (prog1
      (if (theory-incremental-p theory)
          (funcall (theory-checking-function theory)
                   :order-change (get-order-change (theory-order theory) order)
                   :args (theory-args theory))
          (funcall (theory-checking-function theory)
                   :order (theory-order theory)
                   :args (theory-args theory)))
    (setf (theory-order theory) order)))
