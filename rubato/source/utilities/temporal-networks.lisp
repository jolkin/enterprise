(in-package #:rubato/utilities)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; HANDLING CONSTRAINT STRUCTURE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmacro with-temporal-constraints (names network &body body)
  (let (assignments)
    (dolist (name names)
      (push `(,name (find-temporal-constraint ,network ',name))
            assignments))
    `(let ,assignments
       ,@body)))

(defmacro do-stcs ((stc pstn) &body body)
  `(do-constraints (,stc ,pstn)
     (when (typep ,stc 'simple-temporal-constraint)
       ,@body)))

(defmacro do-prob-durs ((ptc pstn) &body body)
  `(do-constraints (,ptc ,pstn)
     (when (typep ,ptc 'probabilistic-temporal-constraint)
       ,@body)))

(defun print-temporal-network (network)
  (print network)
  (do-events (e network)
    (print e))
  (do-constraints (c network)
    (print c)
    (etypecase c
      (simple-temporal-constraint
       (format t "~%    [~a, ~a]" (lower-bound c) (upper-bound c)))
      (simple-contingent-temporal-constraint
       (format t "~%    [~a, ~a] -- uncontrollable" (lower-bound c) (upper-bound c)))
      (probabilistic-temporal-constraint
       (format t "~%    ~a" (dist-parameters c))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; SPECIFYING AND MAKING PROBABILITY DISTRIBUTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun square (number)
  (expt number 2))

(defun get-distribution-statistics (prob-dur)
  (let ((lb)
        (ub)
        (mean)
        (variance)
        (cdf02)
        (cdf98))
    (flet ((param (p) (getf (dist-parameters prob-dur) p)))
      (ecase (dist-type prob-dur)
        (uniform (setf lb (param :lower-bound))
                 (setf ub (param :upper-bound))
                 (setf mean (/ (+ lb ub) 2))
                 (setf variance (/ (square (- ub lb)) 12))
                 (setf cdf02 (+ (* 0.98 lb) (* 0.02 ub)))
                 (setf cdf98 (+ (* 0.02 lb) (* 0.98 ub))))
        (normal (setf lb 0)
                (setf ub +inf+)
                (setf mean (param :mean))
                (setf variance (param :variance))
                ;; Don't let cdf02 fall below lb.
                (setf cdf02 (max lb
                                 (- mean (* 2 (sqrt variance)))))
                (setf cdf98 (+ mean (* 2 (sqrt variance)))))))
    (assert (<= 0 lb cdf02 mean cdf98 ub))
    (values lb ub mean variance cdf02 cdf98)))

(defun make-distribution (prob-dur)
  (apply #'make-instance
         (ecase (dist-type prob-dur)
           (uniform 'continuous-uniform-distribution)
           (normal 'normal-distribution))
         (dist-parameters prob-dur)))
