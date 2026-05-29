(uiop:define-package #:rmpl/mop/class
    (:use #:cl
          #:anaphora
          #:rmpl/doc)
  (:import-from #:c2mop))

(in-package #:rmpl/mop/class)

(defsection @rmpl-dev/mop/class (:title "Class MOP")
  (rmpl-model-class class)
  (rmpl-model-reader-method class)
  (rmpl-model-writer-method class)
  (slot-final-p generic-function))


;;; Object models

(defclass rmpl-model-class (c2mop:standard-class)
  ()
  (:documentation "The meta class for RMPL models of objects."))

(defmethod c2mop:validate-superclass ((class rmpl-model-class) (superclass c2mop:standard-class))
  t)

(defmethod c2mop:validate-superclass ((class rmpl-model-class) (superclass rmpl-model-class))
  "Any RMPL model class can be a superclass of any RMPL model class."
  t)

(defclass rmpl-model-effective-slot-definition (c2mop:standard-effective-slot-definition)
  ((final-p
    :initarg :final
    :initform nil
    :accessor slot-final-p
    :documentation "Can the value of the slot be changed after instantiation? An
    effective slot is final if its direct slot or any of its parents are
    declared final."))
  (:documentation "The metaclass for effective slot definitions on model classes."))

(defclass rmpl-model-direct-slot-definition (c2mop:standard-direct-slot-definition)
  ((final-p
    :initarg :final
    :accessor slot-final-p
    :documentation "Can the value of the slot be changed after
    instantiation?")))

(defmethod c2mop:direct-slot-definition-class ((class rmpl-model-class) &rest initargs)
  "Returns the `RMPL-MODEL-DIRECT-SLOT-DEFINITION` class."
  (declare (ignore initargs))
  (find-class 'rmpl-model-direct-slot-definition))

(defmethod c2mop:effective-slot-definition-class ((class rmpl-model-class) &rest initargs)
  "Returns the `RMPL-MODEL-EFFECTIVE-SLOT-DEFINITION` class."
  (declare (ignore initargs))
  (find-class 'rmpl-model-effective-slot-definition))

(defmethod c2mop:compute-effective-slot-definition ((class rmpl-model-class) name dslotds)
  "Compute effective slot definition. The additional RMPL logic on top of the
base logic is:

+ If *any* direct slot is final, the effective slot is final as well."
  (declare (ignore name))
  (aprog1 (call-next-method)
    (destructuring-bind (this-dslot &rest parent-dslots) dslotds
      (flet ((safe-final-read (x)
               (and (slot-boundp x 'final-p)
                    (slot-value x 'final-p))))
        (if (safe-final-read this-dslot)
            ;; This slot has been declared final in its direct definition.
            (setf (slot-value it 'final-p) t)
            ;; This slot has either been declared not-final or not specified. If
            ;; not specified, need to determine based on parent
            ;; slots. Otherwise, need to make sure it is consistent with parent
            ;; slots.
            (when (some #'safe-final-read parent-dslots)
              (when (slot-boundp this-dslot 'final-p)
                (error "Slot is declared not final, but one or more of its parents are final.~%~S"
                       this-dslot))
              (setf (slot-value it 'final-p) t)))))))

;; Slot readers and writers.

(defclass rmpl-model-reader-method (c2mop:standard-reader-method)
  ())

(defclass rmpl-model-writer-method (c2mop:standard-writer-method)
  ())

(defmethod c2mop:reader-method-class ((class rmpl-model-class) (dslot rmpl-model-direct-slot-definition)
                                      &rest initargs)
  (declare (ignore initargs))
  (find-class 'rmpl-model-reader-method))

(defmethod c2mop:writer-method-class ((class rmpl-model-class) (dslot rmpl-model-direct-slot-definition)
                                      &rest initargs)
  (declare (ignore initargs))
  (find-class 'rmpl-model-writer-method))
