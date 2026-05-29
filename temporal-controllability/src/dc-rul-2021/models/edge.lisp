(in-package :temporal-controllability)

;;; ----------------------------------------------------------------------
;;; Types
;;; ----------------------------------------------------------------------

(defparameter +edge-types+ '(:ordinary :lc :uc))
(deftype edge-type () `(member ,@+edge-types+))

;;; ----------------------------------------------------------------------
;;; Class
;;; ----------------------------------------------------------------------

(defclass edge ()

  ((source
    :initarg :source
    :accessor edge-source
    :documentation "source node")

   (target
    :initarg :target
    :accessor edge-target
    :documentation "target node")

   (weight
    :initarg :weight
    :accessor edge-weight
    :documentation "edge weight")

   (type
    :initarg :type
    :accessor edge-type
    :documentation "edge type (:ordinary, :lc, :uc, or :wait)")

   (wait-on
    :initarg :wait-on
    :initform nil
    :accessor edge-wait-on
    :documentation "optional wait-on node"))
  
  (:documentation "Represents an edge in the STNU distance graph"))

;;; ----------------------------------------------------------------------
;;; Public
;;; ----------------------------------------------------------------------

(defun make-edge (source target weight type &optional wait-on)
  "Return a new edge object"
  (make-instance 'edge :source source :target target :weight weight :type type :wait-on wait-on))

(defmethod edge-equalp ((e1 edge) (e2 edge))
  "Return T if E1 and E2 are the same edge, NIL otherwise"
  (and (equalp (edge-source e1) (edge-source e2))
       (equalp (edge-target e1) (edge-target e2))
       (= (edge-weight e1) (edge-weight e2))
       (equalp (edge-type e1) (edge-type e2))))

(defun print-edge (edge)
  "Print all main slots of EDGE"
  (format t "Edge: type=~A ~A -> ~A, weight=~A"
          (edge-type edge)
          (edge-source edge)
          (edge-target edge)
          (edge-weight edge))
  (when (edge-wait-on edge)
    (format t ", wait-on=~A" (edge-wait-on edge)))
  (format t "~%"))

(defun print-edges (edges)
  "Print list of EDGES"
  (dolist (edge edges)
    (print-edge edge)))
