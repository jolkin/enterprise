(in-package :temporal-controllability)

;;; ----------------------------------------------------------------------
;;; Class
;;; ----------------------------------------------------------------------

(defclass link-bounds ()

  ((x
    :initarg :x
    :initform nil
    :accessor link-bounds-x
    :documentation "lower bound")

   (y
    :initarg :y
    :initform nil
    :accessor link-bounds-y
    :documentation "upper bound"))
  
  (:documentation "Holds lower (x) and upper (y) bounds for a contingent link"))

;;; ----------------------------------------------------------------------
;;; Public
;;; ----------------------------------------------------------------------

(defun make-link-bounds (&key x y)
  "Return a new link-bounds object"
  (make-instance 'link-bounds :x x :y y))
