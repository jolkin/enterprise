(in-package :temporal-controllability)

;;; ----------------------------------------------------------------------
;;; Class
;;; ----------------------------------------------------------------------

(defclass global-struct ()

  ((pf
    :initform (make-hash-table :test 'equal)
    :accessor global-struct-pf
    :documentation "event → potential value")

   (status
    :initform (make-hash-table :test 'equal)
    :accessor global-struct-status
    :documentation "UC-edge → processing status"))
  
  (:documentation "A global state for keeping track of dc-rul-2021 processing status"))

;;; ----------------------------------------------------------------------
;;; Public
;;; ----------------------------------------------------------------------

(defun make-global-struct ()
  "Return a fresh global structure"
  (make-instance 'global-struct))

(defun global-struct-p (obj)
  "Return T if obj is a global structure, NIL otherwise"
  (typep obj 'global-struct))