(in-package :temporal-controllability)

;;; ----------------------------------------------------------------------
;;; Class
;;; ----------------------------------------------------------------------

(defclass local-struct ()
    
  ((cc-loop
    :initform nil
    :accessor local-struct-cc-loop
    :documentation "boolean to represent if we are in a cycle where we are back to the same contingent node")

   (dist
    :initform (make-hash-table :test 'equal)
    :accessor local-struct-dist
    :documentation "node → distance to contingent node C")

   (uuce
    :initform (make-hash-table :test 'equal)
    :accessor local-struct-uuce
    :documentation "set of not yet started processing UC-edges"))
  
  (:documentation "A local state for processing a contingent node"))

;;; ----------------------------------------------------------------------
;;; Public
;;; ----------------------------------------------------------------------

(defun make-local-struct (nodes)
  "Return a local structure initialized for the given STNU"
  (let ((local (make-instance 'local-struct)))
    ;; Initialize dist with infinity for all nodes
    (loop for node in nodes
          do (setf (gethash node (local-struct-dist local)) most-positive-fixnum))
    local))

(defun local-struct-p (obj)
  "Return T if obj is a local structure, NIL otherwise"
  (typep obj 'local-struct))

(defun reset-local-struct (local)
  "Reset the local structure for reuse"
  (setf (local-struct-cc-loop local) nil)
  (clrhash (local-struct-dist local))
  (clrhash (local-struct-uuce local))
  local)
