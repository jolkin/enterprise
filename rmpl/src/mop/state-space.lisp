(uiop:define-package #:rmpl/mop/state-space
    (:use #:cl
          #:alexandria
          #:anaphora
          #:metap
          #:rmpl/doc
          #:rmpl/mop/state-space-class)
  (:import-from #:c2mop)
  (:import-from #:odo))

(in-package #:rmpl/mop/state-space)

(defsection @rmpl-dev/mop/state-space ()
  (state-space class))



(defclass state-space ()
  ()
  (:metaclass state-space-class))

;;; This allows the state-space-class metaclass to be inherited.
(metap:register-m1-m2-pair 'state-space 'state-space-class)

(defvar *unbound-value* (gensym))

(defun determine-initial-value (slot initargs)
  (let ((slot-initargs (c2mop:slot-definition-initargs slot)))
    (loop
      :for initarg :in initargs :by #'cddr
      :for value :in (rest initargs) :by #'cddr
      :when (member initarg slot-initargs)
        :do (return value)
      :finally (return (aif (c2mop:slot-definition-initfunction slot)
                            (funcall it)
                            *unbound-value*)))))

(defmethod shared-initialize ((self state-space) slot-names
                              &rest initargs
                                &key state-space-name)
  ;; Look at every slot in the class
  (let* ((%initargs nil)
         (all-slots (c2mop:class-slots (class-of self)))
         (state-var-slots (remove-if-not (rcurry #'typep 'state-space-state-variable-effective-slot)
                                         all-slots))
         (var-slots (remove-if-not (rcurry #'typep 'state-space-variable-effective-slot)
                                   all-slots)))
    (dolist (slot state-var-slots)
      (let ((slot-name (c2mop:slot-definition-name slot))
            (slot-initargs (c2mop:slot-definition-initargs slot)))
        (setf %initargs (append slot-initargs
                                %initargs))
        (when (or (eql slot-names t)
                  (member slot-name slot-names))
          (let ((init-value (determine-initial-value slot initargs))
                (var-name (format NIL "~a.~a"
                                   state-space-name
                                   (string slot-name))))
            ;; We need to initialize this slot with a state variable. Additionally, if
            ;; an initarg is provided, save it in the annotation (for now)
            (setf (slot-value self slot-name)
                  (odo:make-state-variable (list (slot-value slot 'inner-type))
                                           :name (read-from-string var-name)
                                           :annotations (unless (eql init-value *unbound-value*)
                                                          (list :rmpl/initial-value init-value))))))))
    (dolist (slot var-slots)
      (let ((slot-name (c2mop:slot-definition-name slot))
            (slot-initargs (c2mop:slot-definition-initargs slot)))
        (setf %initargs (append slot-initargs
                                %initargs))
        (when (or (eql slot-names t)
                  (member slot-name slot-names))
          (let ((init-value (determine-initial-value slot initargs)))
            ;; We need to initialize this slot with a variable. Additionally, if
            ;; an initarg is provided, save it in the annotation (for now)
            (setf (slot-value self slot-name)
                  (odo:make-variable (list (slot-value slot 'inner-type))
                                     :annotations (unless (eql init-value *unbound-value*)
                                                    (list :rmpl/initial-value init-value))))))))
    (apply #'call-next-method self slot-names (apply #'remove-from-plist initargs %initargs))))
