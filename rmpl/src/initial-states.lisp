(uiop:define-package #:rmpl/initial-states
    (:use #:cl
          #:alexandria
          #:rmpl/doc
          #:rmpl/namespaces/initial-states))

(in-package #:rmpl/initial-states)

(defsection @rmpl/initial-states (:title "Initial states")
  (initial-state-object generic-function)
  (initial-state-object-names generic-function)
  (get-initial-state function))

(defsection @rmpl-dev/initial-states (:title "Initial states")
  (initial-state class))

(defclass initial-state ()
  ((objects-ht
    :accessor initial-state-objects-ht)))

(defmethod initialize-instance :after ((initial-state initial-state)
                                       &key objects-alist)
  (let ((ht (make-hash-table)))
    (dolist (item objects-alist)
      (setf (gethash (car item) ht) (funcall (compile nil (cdr item)))))
    (setf (initial-state-objects-ht initial-state) ht)))

(defgeneric initial-state-object-names (initial-state)
  (:documentation
   "Returns a list of names for objects in the INITIAL-STATE."))

(defgeneric initial-state-object (initial-state name &optional missing-error-p default-value))

(defmethod initial-state-object-names ((initial-state initial-state))
  (hash-table-keys (initial-state-objects-ht initial-state)))

(defmethod initial-state-object ((initial-state initial-state) name
                                 &optional (missing-error-p t) default-value)
  (multiple-value-bind (existing exists-p)
      (gethash name (initial-state-objects-ht initial-state) default-value)
    (when (and missing-error-p (not exists-p))
      (error "missing value for key"))
    existing))

(defun get-initial-state (name &rest args)
  (apply #'funcall (symbol-initial-state name) args))
