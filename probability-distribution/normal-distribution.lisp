(in-package #:probability-distribution)

(defclass normal-distribution (continuous-probability-distribution)
  ((mean
    :initarg :mean
    :accessor mean)
   (variance
    :initarg :variance
    :accessor variance)))

(defmethod initialize-instance :after
           ((distribution normal-distribution)
            &rest initargs &key mean variance)
  (setf (pdf distribution)
        (lambda (x)
          (/ (handler-case (exp (- (/ (handler-case (expt (- x mean) 2)
                                        (floating-point-overflow () +inf+)
                                        (floating-point-underflow () 0))
                                      (* 2 variance))))
               (floating-point-overflow () +inf+)
               (floating-point-underflow () 0))
             (sqrt (* 2 pi variance)))))
  (setf (cdf distribution)
        (lambda (x) (/ (+ 1 (erf (/ (- x mean) (sqrt (* 2 variance))))) 2))))

;;; Approximate the error function with maximum error 3e-7,
;;; according to Wikipedia.
(defun erf (x)
  (let* ((x1 (abs x))
         (x2 (* x1 x1))
         (x3 (* x2 x1))
         (x4 (* x2 x2))
         (x5 (* x3 x2))
         (x6 (* x3 x3))
         (a1 0.0705230784d0)
         (a2 0.0422820123d0)
         (a3 0.0092705272d0)
         (a4 0.0001520143d0)
         (a5 0.0002765672d0)
         (a6 0.0000430638d0))
    (* (signum x)
       (- 1 (/ 1
               (handler-case (expt (+ 1
                                      (* a1 x1)
                                      (* a2 x2)
                                      (* a3 x3)
                                      (* a4 x4)
                                      (* a5 x5)
                                      (* a6 x6))
                                   16)
                 (floating-point-overflow () +inf+)
                 (floating-point-underflow () 0)))))))
