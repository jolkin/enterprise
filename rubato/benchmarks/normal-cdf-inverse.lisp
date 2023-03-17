(in-package #:rubato/benchmarks)

(defun inverse-erf(value)
  "Find x such that erf(x) = value."
  (assert (<= value 0))
  (let ((high 0.0)
        (low -1.0))
    ;; Binary search to find low
    (iter
      (while (> (erf low) value))
      (setf low (* 2 low)))
    ;; Binary search to find x
    (iter
      (for mid = (mean (list low high)))
      (for diff = (- (erf mid) value))
      ;; (format t "~%~s ~s" mid diff)
      ;; (break)
      (while (< 1e-7 (abs diff)))
      (if (< 0 diff)
          (setf high mid)
          (setf low mid))
      (finally (return mid)))))

(defun inverse-cdf (p)
  "Find x such that normal-cdf(x) = integral_{-inf}^{x} normal-pdf(u) du = p."
  (assert (<= p 0.5))
  (* (sqrt 2)
     (inverse-erf (- (* 2 p) 1))))
