(in-package #:probability-distribution)

(defclass truncated-normal-distribution
          (continuous-probability-distribution)
  ((normal-distribution
    :initarg :base-normal
    :accessor base-normal)
   (lower-bound
    :initarg :lower-bound
    :accessor lower-bound)
   (upper-bound
    :initarg :upper-bound
    :accessor upper-bound)))

(defmethod initialize-instance :after
           ((distribution truncated-normal-distribution)
            &rest initargs &key base-normal lower-bound upper-bound)
  (let ((scale-factor (/ 1 (- (funcall (cdf base-normal) upper-bound)
                              (funcall (cdf base-normal) lower-bound)))))
    (setf (pdf distribution)
          (lambda (x)
            (cond ((< x lower-bound) 0)
                  ((> x upper-bound) 0)
                  (t (* scale-factor (funcall (pdf base-normal) x))))))
    (setf (cdf distribution)
          (lambda (x)
            (cond ((<= x lower-bound) 0)
                  ((>= x upper-bound) 1)
                  (t (* scale-factor
                        (- (funcall (cdf base-normal) x)
                           (funcall (cdf base-normal) lower-bound)))))))))
