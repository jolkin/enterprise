(uiop:define-package #:rmpl/declarations
    (:use #:cl
          #:alexandria
          #:rmpl/doc
          #:trivial-cltl2)
  (:export #:rmpl-declaration))

(in-package #:rmpl/declarations)

(defsection @rmpl-dev/declarations (:title "Declaration definitions")
  "This section defines some macros and functions for defining new Lisp
declarations and generating documentation for them."
  (declaration-lambda-list function)
  (define-rmpl-declaration macro))

(defvar *declaration-documentation* (make-hash-table)
  "Maps declaration symbols to their doc strings.")

(defvar *declaration-lambda-lists* (make-hash-table)
  "Maps declaration symbols to their respective lambda lists.")

(defmethod documentation ((slot symbol) (doc-type (eql 'rmpl-declaration)))
  (nth-value 0 (gethash slot *declaration-documentation*)))

(defmethod (setf documentation) ((new-value string) (slot symbol)
                                 (doc-type (eql 'rmpl-declaration)))
  (setf (gethash slot *declaration-documentation*) new-value))

(defun declaration-lambda-list (decl-name)
  (gethash decl-name *declaration-lambda-lists*))

(defmacro define-rmpl-declaration (name-and-lambda-list lambda-list &body body)
  "Define a handler for declaration specifiers starting with DECL-NAME.

The function defined by this macro is called with two arguments: a declaration
specifier and a environment. It must return two values. The first value must
be :VARIABLE, :FUNCTION, or :DECLARE.

If the first value is :VARIABLE or :FUNCTION then the second value should be a
list of elements of the form (BINDING-NAME KEY VALUE). conses (KEY . VALUE)
will be added to the alist returned by:

   (function-information binding-name env)

 or

   (variable-information binding-name env)

If the first value is :DECLARE then the second value should be a
cons (DECL-NAME . VALUE). VALUE will be returned by:

   (declaration-information decl-name env)

Additionally, the documentation is saved."
  (destructuring-bind (name &rest decl-lambda-list) (ensure-list name-and-lambda-list)
    (multiple-value-bind (remaining-forms declarations doc-string)
        (parse-body body :documentation t)
      (let ((name-gensym (gensym)))
        `(progn
           (setf (documentation ',name 'rmpl-declaration) ,doc-string)
           (setf (gethash ',name *declaration-lambda-lists*) ',decl-lambda-list)
           (define-declaration ,name ,lambda-list
             ,@declarations
             (destructuring-bind (,name-gensym ,@decl-lambda-list)
                 ,(first lambda-list)
               (declare (ignore ,name-gensym))
               ,@remaining-forms)))))))
