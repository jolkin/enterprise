(in-package #:probability-distribution)

(defclass continuous-uniform-distribution
          (continuous-probability-distribution)
  ((lower-bound
    :initarg :lower-bound
    :accessor lower-bound)
   (upper-bound
    :initarg :upper-bound
    :accessor upper-bound)))

(defmethod initialize-instance :after
           ((distribution continuous-uniform-distribution)
            &rest initargs &key lower-bound upper-bound)
  (setf (pdf distribution)
        (lambda (x)
          (cond ((< x lower-bound) 0)
                ((> x upper-bound) 0)
                (t (/ 1 (- upper-bound lower-bound))))))
  (setf (cdf distribution)
        (lambda (x)
          (cond ((<= x lower-bound) 0)
                ((>= x upper-bound) 1)
                (t (/ (- x lower-bound)
                      (- upper-bound lower-bound)))))))
