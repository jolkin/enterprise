(in-package #:mtk-executive)

(defsection @mtk-executive-utils (:title "Utils")
  "Some general purpose utils."
  (class-initargs function)
  (class-initarg-type function))

(defun class-initargs (class-name)
  "Return a list of initargs for CLASS-NAME"
  (let ((class (find-class class-name))
        prototype)
    (c2mop:ensure-finalized class)
    (setf prototype (c2mop:class-prototype class))
    (remove-duplicates
     (loop :for method :in (append (compute-applicable-methods #'initialize-instance (list prototype))
                                   (compute-applicable-methods #'shared-initialize (list prototype t)))
           :appending (function-keywords method)))))

(defgeneric class-initarg-type (class-prototype-or-name initarg)
  (:documentation
   "Given a class prototype or name and an INITARG, return a type specifier for
valid values of the INITARG."))

(defmethod class-initarg-type ((class-name symbol) initarg)
  (let ((class (find-class class-name)))
    (c2mop:ensure-finalized class)
    (class-initarg-type (c2mop:class-prototype class) initarg)))

(defmethod class-initarg-type (prototype initarg)
  (let* ((class (class-of prototype))
         (slots (c2mop:class-slots class))
         (slot (find initarg slots :test #'member :key #'c2mop:slot-definition-initargs)))
    (if (null slot)
        t
        (c2mop:slot-definition-type slot))))
