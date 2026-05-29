;;;; This file contains the frontend macros to define control programs as
;;;; generic functions.

(uiop:define-package #:rmpl/lang/control-program-method
    (:use #:cl
          #:alexandria
          #:rmpl/declarations
          #:rmpl/doc
          #:rmpl/mop/control-program
          #:rmpl/namespaces
          #:rmpl/with-control-programs)
  (:import-from #:rmpl/lang/symbol-defs
                #:define-control-program-generic
                #:define-control-program
                #:primitive
                #:requires
                #:effect
                #:duration))

(in-package #:rmpl/lang/control-program-method)

(defsection @rmpl/lang/control-program-method (:title "Named Control Programs"
                                               :export t)
  "This section describes how to create named control programs."
  (define-control-program-generic macro)
  (define-control-program macro)
  (primitive rmpl-declaration)
  (requires rmpl-declaration)
  (effect rmpl-declaration)
  (duration rmpl-declaration))


;; * Control Programs

(defmacro define-control-program-generic (fun-name lambda-list &body options)
  "Define the generic function that backs the RMPL Control Program with name
~fun-name~. Use for specifying properties that apply to the generic function as
a whole (such as documentation)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (defgeneric ,fun-name ,lambda-list
       (:generic-function-class control-program-generic-function)
       ,@options)
     (setf (symbol-control-program ',fun-name) (fdefinition ',fun-name))
     (fdefinition ',fun-name)))

(defun compile-or-load-rmpl-control-program-generic (fun-name lambda-list)
  "Ensures that ~fun-name~ names a generic function of type
~rmpl-control-program-function~."
  (if (fboundp fun-name)
      (check-type (fdefinition fun-name) control-program-generic-function)
      (c2mop:ensure-generic-function fun-name
                                     :lambda-list lambda-list
                                     :generic-function-class 'control-program-generic-function))
  (setf (symbol-control-program fun-name) (fdefinition fun-name)))

(defun has-primitive-declaration-p (declarations-list)
  (loop :for list :in declarations-list
          :thereis (loop :for decl :in (rest list)
                           :thereis (eql (first decl) 'primitive))))

(defmacro define-control-program (name &rest args)
  "Define an RMPL Control Program Method. Specializers are allowed in the lambda
list."
  (let* ((lambda-list (first args)))
    (multiple-value-bind (non-specialized-lambda-list variable-names)
        (make-normal-lambda-list lambda-list :allow-specializers t)
      (let* ((qualifiers (when (keywordp (first args))
                           (list (first args))))
             (lambda-list (if qualifiers (second args)
                              (first args))))
        (multiple-value-bind (remaining-forms declarations doc-string)
            (parse-body (if qualifiers (rest (rest args)) (rest args))
                        :documentation t)
          ;; If an argument is unused in RMPL, it's still likely it means
          ;; something to the agent. Do not warn about unused arguments in
          ;; primitive control programs.
          (when (has-primitive-declaration-p declarations)
            (push `(declare (ignorable ,@variable-names))
                  declarations))
          `(progn
             (eval-when (:compile-toplevel :execute :load-toplevel)
               ;; This is needed to ensure that the method is created with the
               ;; correct method class.
               (compile-or-load-rmpl-control-program-generic
                ',name ',non-specialized-lambda-list))
             (defmethod ,name ,@qualifiers ,lambda-list
               ,@(when doc-string (list doc-string))
               ,@declarations
               (with-control-programs () ,@remaining-forms))))))))


;; * Declarations

;; ** Primitive Declaration

(define-rmpl-declaration (primitive &rest agents) (spec env)
  "A primitive declaration states that the body of this method is performed by
the named ~agents~."
  (declare (ignore env))
  (values :declare (cons 'primitive agents)))

;; ** Requires Declaration

(define-rmpl-declaration (requires wff) (spec env)
  "States that the associated ~wff~ must be ensured to true before/while this
method executes."
  (declare (ignore env))
  (values :declare (cons 'requires wff)))

;; ** Effect Declaration

(define-rmpl-declaration (effect wff) (spec env)
  "An effect states that the method will ensure ~wff~ is true."
  (declare (ignore env))
  (values :declare (cons 'effect wff)))

;; ** Duration Declaration

(define-rmpl-declaration (duration duration-desc &key contingent) (spec env)
  "Duration Declaration"
  (declare (ignore env))
  (assert (listp duration-desc))
  (values :declare (cons 'duration (list duration-desc :contingent contingent))))


(defun make-normal-lambda-list (specialized-lambda-list &key allow-specializers)
  (multiple-value-bind (required-args optional-args
                        rest-arg keyword-args allow-other-keys-p
                        aux-arg key-p)
      (parse-ordinary-lambda-list specialized-lambda-list :allow-specializers allow-specializers)
    (declare (ignore aux-arg))
    (values
     `(,@(mapcar (lambda (x)
                   (if (listp x)
                       (first x)
                       x))
                 required-args)
       ,@(when optional-args
           `(&optional ,@(mapcar #'first optional-args)))
       ,@(when rest-arg
           `(&rest ,rest-arg))
       ,@(when key-p
           '(&key))
       ,@(when keyword-args
           (mapcar (compose #'second #'first) keyword-args))
       ,@(when allow-other-keys-p
           '(&allow-other-keys)))
     `(,@(mapcar (lambda (x)
                   (if (listp x)
                       (first x)
                       x))
                 required-args)
       ,@(when optional-args
           (mapcar #'first optional-args))
       ,@(when rest-arg
           `(,rest-arg))
       ,@(when keyword-args
           (mapcar (compose #'second #'first) keyword-args))))))
