(uiop:define-package #:opsat-v3/propagation/props/macros
    (:use #:cl
          #:opsat-v3/propagation/props/defs
          #:opsat-v3/state-space/defs
          #:opsat-v3/propagation/xvectors
          #:opsat-v3/constraint-system/defs
          #:opsat-v3/constraint-system/simple-propagation-impl
          #:opsat-v3/doc
          #:alexandria)
  (:reexport #:opsat-v3/propagation/props/defs
             #:opsat-v3/propagation/xvectors
             #:opsat-v3/constraint-system/defs)
  (:export #:-constraint-system-
           #:-state-space-))

(in-package :opsat-v3/propagation/props/macros)

(defsection @opsat-v3-dev/propagation/props/defs (:title "Propagator Base")
  "This section describes the basic functionality provided for writing
propagators.

The `:OPSAT-V3/PROPAGATION/PROPS/MACROS` package should be imported into
any package that implements a propagator."
  (define-propagator macro)
  (define-propagation-method macro)
  (define-propagator-subscriber macro)
  (define-propagator-split-method macro)
  (define-propagator-split-count macro)
  (with-propagation-lexical-env macro))

(defun make-binding-forms-for-slot (prop-name prop-type constraint-system-name state-space-name read-only slot-desc)
  (let* ((function-prefix (concatenate 'string (string prop-type) "/"))
         (slot-name (first slot-desc))
         (slot-type (getf (rest (rest slot-desc)) :type))
         (slot-function (intern (concatenate 'string function-prefix (string slot-name))))
         (real-slot-function (intern (concatenate 'string "%" (string slot-function))))
         (slot-generation-function (intern (concatenate 'string
                                                        (string real-slot-function)
                                                        (string '-generation))))
         (binding-name (gensym (string slot-name)))
         (flet-reader-name (gensym (string slot-function)))
         (flet-reader `(,flet-reader-name () ,binding-name))
         (binding-form nil)
         (symbol-macrolet-name (intern (concatenate 'string "-" (string slot-name) "-")))
         (symbol-macrolet-form `(,symbol-macrolet-name (,flet-reader-name)))
         (read-only-p (or
                       read-only
                       (getf (rest (rest slot-desc)) :read-only)))
         (cleanup-form nil)
         (copy-needed-form nil)
         (declarations nil))

    (ecase slot-type
      (:variable
       (setf binding-form `(,binding-name (state-space/get-variable
                                           ,state-space-name
                                           (,real-slot-function ,prop-name)))))
      ((:int :boolean :real :constant-vector :predicate :function :list)
       (setf binding-form `(,binding-name (,real-slot-function ,prop-name))))
      (:variable-or-constant
       (setf binding-form `(,binding-name (let ((val (,real-slot-function ,prop-name)))
                                            (if (prop-var-ref-p val)
                                                (state-space/get-variable
                                                 ,state-space-name
                                                 (prop-var-ref/index val))
                                                val)))))
      ((:variable-vector :variable-or-constant-vector)
       (setf binding-form `(,binding-name (make-xvector :type ,slot-type
                                                        :state-space ,state-space-name
                                                        ,@(unless read-only-p
                                                            `(:dirty-p (= (copying-simple-cs/generation ,constraint-system-name)
                                                                          (,slot-generation-function ,prop-name))))
                                                        :vector (,real-slot-function ,prop-name))))
       (push `(dynamic-extent ,binding-name) declarations)
       (unless read-only-p
         (setf copy-needed-form `(and (xvector/dirty-p ,binding-name)
                                      (/= (copying-simple-cs/generation ,constraint-system-name)
                                          (,slot-generation-function ,prop-name))))
         (setf cleanup-form `(unless (eq (xvector/vector ,binding-name)
                                         (,real-slot-function ,prop-name))
                               (setf (,slot-generation-function ,prop-name)
                                     (copying-simple-cs/generation ,constraint-system-name))
                               (setf (,real-slot-function ,prop-name)
                                     (xvector/vector ,binding-name)))))))
    (values binding-form flet-reader symbol-macrolet-form copy-needed-form cleanup-form declarations)))

(defmacro with-propagation-lexical-env ((prop-name prop-type constraint-system-name
                                                   state-space-name
                                                   &optional read-only)
                                        &body body)
  "Executes `BODY` inside of a lexical environment that introduces
implicit variables representing the values held in the slots of
`PROP-NAME`.

`PROP-NAME` is the name to which the propagator is bound in the
containing environment.

`PROP-TYPE` is a symbol naming the type of the propagator.

`CONSTRAINT-SYSTEM-NAME` is the name to which the propagation constraint-system
is bound in the containing environment.

If `READ-ONLY` is `T`, then cleanup forms will not be executed after
`BODY` and the slot writers will not be generated.

Within the lexical environment in which `BODY` is executed, the symbol
`-CONSTRAINT-SYSTEM-` will be bound to the constraint-system instance and
`-STATE-SPACE-` will be bound to the state-space instance. Additionally, for
each slot in the propagator's definition, the value of that slot will be bound
to `-SLOT-NAME-`. The appropriate dereferencing will be done so that while slot
`A` may actually contain a variable ID, `-A-` will be bound to the actual
variable instance.

Any slot that contains a vector that may hold a variable will be
presented to `BODY` as an `XVECTOR` object. See
`@OPSAT-V3-DEV/PROPAGATION/XVECTORS` section for more details.

If writing is allowed to slots, then cleanup forms are placed after
`BODY` that detect if a slot was modified. If a modification is
detected, then the propagator is copied as necessary (and generation
counters updated) before the changes are written to the structure.

Last, the values that are bound to the `-SLOT-NAME-` variables must
*not* escape the dynamic scope of this macro. This particularly
affects any `XVECTOR` as those may be stack allocated."
  (let* ((slots (assoc-value *propagator-slots* prop-type))
         (copy-function-name (intern (concatenate 'string (string '%copy-) (string prop-type))))
         (let-forms nil)
         (flet-forms nil)
         (macrolet-forms nil)
         (copy-needed-forms nil)
         (cleanup-forms nil)
         (declarations nil))
    (dolist (slot-desc slots)
      (multiple-value-bind (binding-form flet-reader macrolet-form copy-needed-form cleanup-form
                                         declaration-forms)
          (make-binding-forms-for-slot prop-name prop-type constraint-system-name state-space-name read-only slot-desc)
        (when binding-form
          (push binding-form let-forms))
        (when flet-reader
          (push flet-reader flet-forms))
        (when macrolet-form
          (push macrolet-form macrolet-forms))
        (when copy-needed-form
          (push copy-needed-form copy-needed-forms))
        (when cleanup-form
          (push cleanup-form cleanup-forms))
        (when declaration-forms
          (appendf declarations declaration-forms))))

    `(let ((-constraint-system- ,constraint-system-name)
           (-state-space- ,state-space-name)
           ,@let-forms)
       (declare (ignorable -constraint-system- -state-space-))
       ,(when declarations
          `(declare ,@declarations))
       (flet ,flet-forms
         (declare (inline ,@(mapcar #'first flet-forms)))
         (declare (ignorable ,@(mapcar (lambda (x)
                                         (list 'function (first x)))
                                       flet-forms)))
         (symbol-macrolet ,macrolet-forms
           (prog1 (progn ,@body)
             (when (or ,@copy-needed-forms)
               (setf ,prop-name (,copy-function-name ,prop-name))
               (setf (prop-base/generation ,prop-name) (copying-simple-cs/generation ,constraint-system-name))
               (constraint-system/update-propagator-pointer! ,constraint-system-name (prop-base/index ,prop-name) ,prop-name))
             ,@cleanup-forms))))))

(defmacro define-propagation-method ((propagator)
                                     ()
                                     &body body)
  "Define a function that is called any time one of the conditions
specified in `DEFINE-PROPAGATOR-SUBSCRIBER` is met.

`PROPAGATOR` can be either a symbol naming the propagator type, or a
 list of the form `(PROPAGATOR-NAME PROPAGATOR-TYPE)`. If
 `PROPAGATOR-NAME` is used, then the propagator instance will be bound
 to that variable within `BODY`, otherwise it is just `GENSYM`ed.

`BODY` is exectued within a `WITH-PROPAGTION-LEXICAL-ENV` form where
writing is allowed."
  (let ((constraint-system-name (gensym))
        (state-space-name (gensym))
        (propagator-type)
        (propagator-type-for-env)
        (var))
    (cond
      ((symbolp propagator)
       (setf var (gensym "VAR")
             propagator-type propagator))
      ((listp propagator)
       (unless (length= 2 propagator)
         (error "If a list, PROPAGATOR must contain exactly two elements."))
       (setf var (first propagator)
             propagator-type (second propagator))))
    (if (eql (assoc-value *propagator-parents* propagator-type) 'prop-base)
        (setf propagator-type-for-env propagator-type)
        (setf propagator-type-for-env (assoc-value *propagator-parents* propagator-type)))
    `(defmethod run-propagator! ((,var ,propagator-type) ,constraint-system-name ,state-space-name)
       (with-propagation-lexical-env (,var ,propagator-type-for-env ,constraint-system-name ,state-space-name)
         ,@body))))

(defmacro define-propagator-subscriber (((var propagator-type)) &body body)
  "Define a function that is called when the constraint-system is figuring out
the conditions under which to schedule `PROPAGATOR-TYPE`. `BODY` is exectued
with a `WITH-PROPAGATION-LEXICAL-ENV` form with `READ-ONLY` set to `T`."
  (let ((constraint-system-name (gensym))
        (state-space-name (gensym)))
    `(defmethod propagator/subscribe! ((,var ,propagator-type) ,constraint-system-name ,state-space-name)
       (with-propagation-lexical-env (,var ,propagator-type ,constraint-system-name ,state-space-name t)
         ,@body))))

(defmacro define-propagator-split-method ((propagator-type) nil &body body)
  (let ((propagator-name (gensym))
        (constraint-system-name (gensym))
        (state-space-name (gensym))
        (propagator-type-for-env))
    (if (eql (assoc-value *propagator-parents* propagator-type) 'prop-base)
        (setf propagator-type-for-env propagator-type)
        (setf propagator-type-for-env (assoc-value *propagator-parents* propagator-type)))
    `(progn
       (defmethod propagator/can-split-p ((,propagator-name ,propagator-type))
         t)
       (defmethod propagator/split-advice ((,propagator-name ,propagator-type) ,constraint-system-name
                                           ,state-space-name)
         (with-propagation-lexical-env (,propagator-name ,propagator-type-for-env ,constraint-system-name
                                                         ,state-space-name t)
           ,@body)))))

(defmacro define-propagator-split-count ((propagator-type) nil &body body)
  (let ((propagator-name (gensym))
        (constraint-system-name (gensym))
        (state-space-name (gensym))
        (propagator-type-for-env))
    (if (eql (assoc-value *propagator-parents* propagator-type) 'prop-base)
        (setf propagator-type-for-env propagator-type)
        (setf propagator-type-for-env (assoc-value *propagator-parents* propagator-type)))
    `(defmethod propagator/split-count ((,propagator-name ,propagator-type) ,constraint-system-name
                                         ,state-space-name)
       (with-propagation-lexical-env (,propagator-name ,propagator-type-for-env ,constraint-system-name
                                                       ,state-space-name t)
         ,@body))))

(defun resolve-description-vars (desc)
  (mapcar (lambda (x)
            (if (and (listp x)
                     (eql (first x) :var))
                (format nil "~S" (odo:name (state-space/get-variable
                                                     *active-state-space*
                                                     (second x))))
                x))
          desc))

(defmethod propagator-description (p)
  (if *active-state-space*
      (princ-to-string (apply #'concatenate 'string
                              (resolve-description-vars (propagator/describe p))))
      (princ-to-string p)))
