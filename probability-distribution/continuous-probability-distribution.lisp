(in-package #:probability-distribution)

;;; A continuous probability distribution has a pdf and cdf
;;; that support evaluation over [+-inf+, +inf+].
(defclass continuous-probability-distribution ()
  ((pdf
    :initarg :pdf
    :accessor pdf)
   (cdf
    :initarg :cdf
    :accessor cdf)))
