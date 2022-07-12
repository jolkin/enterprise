;; Profiling stuff
(in-package :mtk-utils)

;;; A more granular profiling system - should ultimately be moved
;;; somewhere else (mtk-utils?).
(defvar *time-it-db* (make-hash-table :test #'equalp))

(defun time-it-reset ()
  (clrhash *time-it-db*))

(defmacro time-it (label form)
  `(let ((start-time nil)
         (end-time nil)
         (result nil))
     ;;(format t "In ~a~%" ,label)
     (setf start-time (get-internal-real-time))
     (setf result ,form)
     (setf end-time (get-internal-real-time))
     ;;(format t "~a time: ~a ms~%" ,label (- end-time start-time))
     ;; Record this data point
     (setf (gethash ,label *time-it-db*)
           (push (- end-time start-time) (gethash ,label *time-it-db*)))

     result))


(defun time-it-get-samples (label)
  " Return the raw sample data "
  (gethash label *time-it-db*))

(defun time-it-max (label)
  " Return the max "
  (let* ((samples (gethash label *time-it-db*))
         (m 0))
    (dolist (x samples)
      (setf m (max m x)))
    m))

(defun time-it-min (label)
  " Return the max "
  (let* ((samples (gethash label *time-it-db*))
         (m 0))
    (dolist (x samples)
      (setf m (min m x)))
    m))

(defun time-it-mean (label)
  " Return the mean! "
  (let* ((samples (time-it-get-samples label))
         (sum 0))
    (dolist (x samples)
      (incf sum x))
    (float (/ sum
              (length samples)))))

(defun time-it-num-samples (label)
  " Return the number of samples! "
  (length (time-it-get-samples label)))

(defun time-it-variance (label)
  "Return the variance (unbiased estimator version)! "
  (let* ((samples (time-it-get-samples label))
         (u (time-it-mean label))
         (N (time-it-num-samples label))
         (sum-sq 0))
    (dolist (x samples)
      (incf sum-sq (* (- x u) (- x u))))

    (if (= N 1)
        0.0
        (float (/ sum-sq
                  (- N 1))))))

(defun time-it-std-dev (label)
  "Return the std. dev. (unbiased estimator version)! "
  (sqrt (time-it-variance label)))


(defun time-it-print-stats ()
  (format t "Means:~%")
  (loop for label being the hash-keys of *time-it-db* do
       (format t "  ~a: ~a~%" label (time-it-mean label))))


(defun time-it-label-stats(label)
  (let* ((stats (make-hash-table :test #'equalp)))
    (setf (gethash "mean" stats)
          (time-it-mean label))
    (setf (gethash "stddev" stats)
          (time-it-std-dev label))
    (setf (gethash "N" stats)
          (time-it-num-samples label))
    (setf (gethash "min" stats)
          (time-it-min label))
    (setf (gethash "max" stats)
          (time-it-max label))
    stats))
