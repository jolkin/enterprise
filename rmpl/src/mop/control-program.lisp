(uiop:define-package #:rmpl/mop/control-program
    (:use #:cl
          #:alexandria
          #:rmpl/doc
          #:rmpl/mop/implicit-state-var-evaluation-time)
  (:import-from #:c2mop)
  (:import-from #:odo)
  (:import-from #:rmpl/lang/symbol-defs
                #:at
                #:duration
                #:effect
                #:over
                #:primitive
                #:requires
                #:simple)
  (:import-from #:rmpl/lang/foreign-symbol-defs))

(in-package #:rmpl/mop/control-program)

(defsection @rmpl-dev/mop/control-program (:title "RMPL Control Program Generic Functions")
  "When using RMPL to write control programs directly, any named control program
is represented as a generic function. These generic functions (and their
associated methods) are represented using custom metaclasses using the Common
Lisp's MOP.

When called directly, these generic functions return ~(VALUES)~. However, we aim
for future versions of RMPL to allow executives to hook into these generic
functions, so that calling them will actually cause the executive to begin
executing.

The actual function used to generate the automaton for the control program is
stored in the ~BODY-FUNCTION~ slot of the method."
  (control-program-generic-function class)
  (control-program-method class)
  (control-program-method/primitive (reader control-program-method))
  (control-program-method/body-function (reader control-program-method))
  (control-program-method/duration (reader control-program-method))
  (control-program-method/duration-contingent-p (reader control-program-method))
  (control-program-method/duration-form (reader control-program-method))
  (control-program-method/effect (reader control-program-method))
  (control-program-method/effect-form (reader control-program-method))
  (control-program-method/requires (reader control-program-method))
  (control-program-method/requires-form (reader control-program-method)))

(defclass control-program-generic-function (c2mop:standard-generic-function)
  ()
  (:metaclass c2mop:funcallable-standard-class)
  (:documentation "The metaclass for generic functions describing RMPL control
programs."))

(defmethod c2mop:generic-function-method-class ((gf control-program-generic-function))
  (find-class 'control-program-method))

(defclass control-program-method (c2mop:standard-method)
  ((primitive
    :initarg :primitive
    :initform nil
    :reader control-program-method/primitive)
   (duration-form
    :initform nil
    :initarg :duration-form
    :reader control-program-method/duration-form)
   (requires-form
    :initform nil
    :initarg :requires-form
    :reader control-program-method/requires-form)
   (effect-form
    :initform nil
    :initarg :effect-form
    :reader control-program-method/effect-form)
   (duration-contingent-p
    :initarg :duration-contingent-p
    :initform nil
    :reader control-program-method/duration-contingent-p)
   (duration
    :initarg :duration
    :initform nil
    :reader control-program-method/duration)
   (requires
    :initarg :requires
    :initform nil
    :reader control-program-method/requires)
   (effect
    :initarg :effect
    :initform nil
    :reader control-program-method/effect)
   (body-function
    :initarg :body-function
    :reader control-program-method/body-function)))

(defun lambda-list-parameter-names (lambda-list)
  (multiple-value-bind (required-args
                        optional-args
                        rest-arg
                        keyword-args)
      (parse-ordinary-lambda-list lambda-list :allow-specializers t)
    `(,@(mapcar (lambda (x)
                  (if (listp x)
                      (first x)
                      x))
                required-args)
      ,@(mapcar #'first optional-args)
      ,@(when rest-arg
          (list rest-arg))
      ,@(mapcar (compose #'second #'first)
                keyword-args))))

(defun make-method-property-lambda-form (method extra-args &rest body)
  (let* ((lambda-list (c2mop:method-lambda-list method))
         (arg-names (lambda-list-parameter-names lambda-list)))
    `(lambda (,@extra-args ,@lambda-list)
       (declare (ignorable ,@arg-names))
       ,@body)))

(defun make-method-duration-lambda (method duration-form)
  (let ((from (gensym))
        (to (gensym))
        (contingent-p (gensym)))
    (make-method-property-lambda-form
     method
     (list from to contingent-p)
     `(flet ((simple (&rest args)
               (odo:make-constraint (apply #'odo:simple-temporal ,from ,to args)
                                    :contingent-p ,contingent-p)))
        ,duration-form))))

(defun extract-relevant-state-constraint-forms (time-point form)
  (assert (listp form))
  (ecase (first form)
    (rmpl/lang/foreign-symbol-defs:and
     (mappend (curry #'extract-relevant-state-constraint-forms time-point) (rest form)))
    (at
     (when (eql (second form) time-point)
       (list (third form))))
    (over
     (when (eql (second form) time-point)
       (list (third form))))))

(defun make-state-constraint-lambda-body-for-time-point (time-point form)
  (let ((forms (extract-relevant-state-constraint-forms time-point form)))
    `(let ((*implicit-state-var-evaluation-time* odo:+current-time+))
       (mapcar #'odo:make-state-constraint (list ,@forms)))))

(defun make-method-requires-lambda (method requires-form)
  (values
   (make-method-property-lambda-form
    method nil
    `(values
      ,(make-state-constraint-lambda-body-for-time-point :start requires-form)
      ,(make-state-constraint-lambda-body-for-time-point :all requires-form)
      ,(make-state-constraint-lambda-body-for-time-point :end requires-form)))))

(defun make-method-effect-lambda (method requires-form)
  (values
   (make-method-property-lambda-form
    method nil
    `(values
      ,(make-state-constraint-lambda-body-for-time-point :start requires-form)
      ,(make-state-constraint-lambda-body-for-time-point :end requires-form)))))

(defmethod initialize-instance :after ((method control-program-method) &key body-function)
  (when-let (form (control-program-method/duration-form method))
    (setf (slot-value method 'duration)
          (compile nil (make-method-duration-lambda method form))))
  (when-let (form (control-program-method/requires-form method))
    (setf (slot-value method 'requires)
          (compile nil (make-method-requires-lambda method form))))
  (when-let (form (control-program-method/effect-form method))
    (setf (slot-value method 'effect)
          (compile nil (make-method-effect-lambda method form))))
  (setf (slot-value method 'body-function) (compile nil body-function)))

(c2mop:ensure-finalized (find-class 'control-program-method))

(defmethod c2mop:make-method-lambda ((gf control-program-generic-function)
                                     m
                                     lambda-expression
                                     env)
  (values
   `(lambda (method-args next-method &key generic-function method)
      (declare (ignore method-args next-method generic-function method))
      ;; This is a placeholder. Evaentually, I would like to make it so that
      ;; calling a control program will actually cause it to be executed (after
      ;; planning). To do so, we probably need access to METHOD (which is why
      ;; this is here instead of just rewriting the body in
      ;; DEFINE-CONTROL-PROGRAM).
      (values))
   (list* :body-function lambda-expression
          (method-initargs-from-declarations lambda-expression))))

(defun method-initargs-from-declarations (lambda-expression)
  "Given a LAMBDA-EXPRESSION, return a list of initargs for the corresponding
CONTROL-PROGRAM-METHOD based on its declarations."
  (let (out)
    (multiple-value-bind (remaining-forms declarations doc-string)
        (parse-body (rest (rest lambda-expression)) :documentation t)
      (declare (ignore remaining-forms doc-string))
      (dolist (d declarations)
        (dolist (statement (rest d))
          (case (first statement)
            (primitive
             (push t out)
             (push :primitive out))
            (duration
             (push (second statement) out)
             (push :duration-form out)
             (push (getf (rest (rest statement)) :contingent) out)
             (push :duration-contingent-p out))
            (effect
             (push (second statement) out)
             (push :effect-form out))
            (requires
             (push (second statement) out)
             (push :requires-form out))))))
    out))
