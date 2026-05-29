(uiop:define-package #:rmpl/mop/state-space-class
    (:use #:cl
          #:alexandria
          #:anaphora
          #:rmpl/doc
          #:rmpl/mop/implicit-state-var-evaluation-time
          #:rmpl/utils/type-expand)
  (:import-from #:c2mop))

(in-package #:rmpl/mop/state-space-class)

(defsection @rmpl-dev/mop/state-space-class ()
  (inner-type generic-function)
  (state-space-class class)
  (state-space-slot-control-p (reader state-space-direct-slot))
  (state-space-slot-control-p (reader state-space-effective-slot))
  (state-space-state-variable-effective-slot class)
  (state-space-variable-effective-slot class))



(defclass state-space-class (implicit-state-var-evaluation-mixin c2mop:standard-class)
  ()
  (:documentation "The meta class for RMPL state spaces."))

(defmethod c2mop:validate-superclass ((class state-space-class) (superclass c2mop:standard-class))
  t)

(defmethod c2mop:validate-superclass ((class state-space-class) (superclass state-space-class))
  "Any RMPL state space class can be a superclass of any RMPL state space
class."
  t)


;; * Direct slots

(defclass state-space-direct-slot (c2mop:standard-direct-slot-definition)
  ((finalp
    :initarg :finalp
    :initarg :final-p
    :initform nil)
   (control
    :initarg :control
    :initform nil
    :reader state-space-slot-control-p)
   (inner-type
    :reader inner-type))
  (:documentation
   "The direct slot definition for state spaces. A slot can be defined as being
a parameter (a variable that does not change over time) by setting =:finalp= to
T, otherwise the slot is assumed to be a state variable."))

(defmethod initialize-instance :after ((self state-space-direct-slot)
                                       &key type
                                       &allow-other-keys)
  ;; Record the type the user provided.
  (setf (slot-value self 'inner-type) (type-expand type))
  (setf (c2mop:slot-definition-type self) t))

(defmethod c2mop:direct-slot-definition-class ((class state-space-class)
                                               &rest initargs)
  (declare (ignore initargs))
  (find-class 'state-space-direct-slot))


;; * Effective slots

(defclass state-space-effective-slot (c2mop:standard-effective-slot-definition)
  ((inner-type)
   (control
    :reader state-space-slot-control-p)))

(defclass state-space-variable-effective-slot (state-space-effective-slot)
  ())

(defclass state-space-state-variable-effective-slot (state-space-effective-slot)
  ())

(defvar *effective-slot-type* nil)

(defvar *effective-slot-inner-type* t)

(defmethod c2mop:effective-slot-definition-class ((class state-space-class) &rest initargs)
  (declare (ignore initargs))
  (if *effective-slot-type*
      *effective-slot-type*
      (call-next-method)))

(defun determine-slot-type (class name dslotds)
  (declare (ignore class name))
  (let* ((finalp nil)
         (controlp nil)
         (types (remove nil (mapcar (rcurry #'slot-value 'inner-type) dslotds)))
         (effective-type (pop types)))

    (dolist (dslotd dslotds)
      (when (slot-value dslotd 'finalp)
        (setf finalp t))
      (when (state-space-slot-control-p dslotd)
        (setf controlp t)))

    (unless effective-type
      (error "A type must be declared for this slot!"))
    (unless (every (curry #'subtypep effective-type) types)
      (error "The effective type must be a subtype of all parent types!"))

    (values
     (if finalp
         (find-class 'state-space-variable-effective-slot)
         (find-class 'state-space-state-variable-effective-slot))
     effective-type
     controlp)))

(defmethod c2mop:compute-effective-slot-definition ((class state-space-class) name dslotds)
  (multiple-value-bind (*effective-slot-type* *effective-slot-inner-type* controlp)
      (determine-slot-type class name dslotds)
    (aprog1 (call-next-method)
      (setf (slot-value it 'control) controlp)
      (when *effective-slot-type*
        (setf (slot-value it 'inner-type) *effective-slot-inner-type*)))))
