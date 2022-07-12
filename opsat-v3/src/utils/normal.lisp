(uiop:define-package #:opsat-v3/utils/normal
    (:use #:cl
          #:opsat-v3/doc))

(in-package #:opsat-v3/utils/normal)

(defsection @opsat-v3-dev/utils/normal (:title "Normal Distribution Helpers")
  (gaussian-cdf function))

;; ERF approximation from aytonb
(defun erf (x)
  (let ((te (/ 1 (+ 1 (* 0.5 (abs x)))))
        (tau))
    (setf tau (* te (exp (+ (* -1 (expt x 2))
                            -1.26551223
                            (* 1.00002368 te)
                            (* 0.37409196 (expt te 2))
                            (* 0.09678418 (expt te 3))
                            (* -0.18628806 (expt te 4))
                            (* 0.27886807 (expt te 5))
                            (* -1.13520398 (expt te 6))
                            (* 1.48851587 (expt te 7))
                            (* -0.82215223 (expt te 8))
                            (* 0.17087277 (expt te 9))))))
    (cond
      ((>= x 0)
       (return-from erf (- 1 tau)))
      ((< x 0)
       (return-from erf (- tau 1))))))

(defun cdf (x)
  (/ (1+ (erf (/ x (sqrt 2)))) 2))

(defun gaussian-cdf (x mu sigma)
  (cdf (/ (- x mu) sigma)))
