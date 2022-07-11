;; This file contains an assortment of functions intended to operate on the lisp langage.
;; For example:
;; * There is a method that checks if two of the objects that represent methods are equal.
;; * There is a method that parses the syntactic form of (defmethod ...)
;; ...
;; Please contribute any such assorted functions here, until (if ever) some discernable
;; organizational pattern appears.

(in-package #:clos-utils)

(defmethod equal-methods ((method1 standard-method) (method2 standard-method))
  "Returns t if two standard-methods have the same generic-function and specializers, nil otherwise."
  (and (eql (closer-mop:method-generic-function method1) (closer-mop:method-generic-function method2))
       (equal (closer-mop:method-specializers method1) (closer-mop:method-specializers method2))) )


(defun parse-defmethod (defmethod-args &key (allow-doc-at-end nil))
  "Given a defmethod form or just the arguments to a defmethod form, returns the components in the defmethod as a list:
  (method-name qualifiers spec-lambda-list documentation declarations forms)."
  (let (;; variables used to keep track of state and parsing progression
        (state :defmethod) ;; state progression: '(:defmethod :name :qualifiers :lambda-list :documentation :declarations :forms)
        (defmethod-args-pointer defmethod-args)
        (curr nil)
        ;; return values
        (method-name nil)
        (qualifiers nil)
        (spec-lambda-list nil)
        (documentation nil)
        (declarations nil)
        (forms nil))
    (flet ((next () (setf defmethod-args-pointer (cdr defmethod-args-pointer)))
           (is-last () (null (cdr defmethod-args-pointer))))
      (loop until (null defmethod-args-pointer) do
           (setf curr (car defmethod-args-pointer))
           (case state
             (:defmethod (if (eql curr 'defmethod) (next))
                 (setf state :name))
             (:name (setf method-name curr)
                    (next)
                    (setf state :qualifiers))
             (:qualifiers (if (listp curr)
                              (setf state :lambda-list)
                              (progn (push curr qualifiers) (next))))
             (:lambda-list (setf spec-lambda-list curr)
                           (next)
                           (setf state :documentation))
             (:documentation (if (stringp curr)
                                 (if (and (is-last) (not allow-doc-at-end))
                                     (progn (push curr forms) (next))
                                     (progn (setf documentation curr) (next)))
                                 (setf state :declarations)))
             (:declarations (if (and (listp curr) (eql (car curr) 'declare))
                                (progn (push curr declarations) (next))
                                (setf state :forms)))
             (:forms (setf forms defmethod-args-pointer)
                     (setf defmethod-args-pointer nil)))))
    (values method-name (reverse qualifiers) spec-lambda-list documentation (reverse declarations) forms)))


(defun compute-class-inheritance-table (class-name &optional (inheritance-table (make-hash-table)))
  "Returns a hashtable, in which each key is a symbol name of a class,
   and the values are a list of superclasses for that class.
   The class designated by CLASS-NAME is included as a key in the table."
  ;; get the direct superclasses of CLASS-NAME
  (let ((direct-superclasses (mapcar #'class-name (closer-mop:class-direct-superclasses (find-class class-name)))))
    ;; record the direct superclasses of CLASS-NAME
    (setf (gethash class-name inheritance-table) direct-superclasses)
    ;; recursively record the direct superclasses
    (loop for direct-superclass in direct-superclasses do
       (compute-class-inheritance-table direct-superclass inheritance-table)))
  inheritance-table)

(defun compute-class-inheritance-list (class-name &optional (inheritance-list '()))
  "Returns a list of classes from which CLASS-NAME inherits.
   CLASS-NAME must be the symbol-name of a class.
   The returned list contains the symbol-name of classes (in no particular order).
   CLASS-NAME is not included in the list."
  (let ((direct-superclasses (mapcar #'class-name (closer-mop:class-direct-superclasses (find-class class-name)))))
    (loop for direct-superclass in direct-superclasses do
         (pushnew direct-superclass inheritance-list)
         (setf inheritance-list (compute-class-inheritance-list direct-superclass inheritance-list))))
  inheritance-list)

(defun is-keyword? (symbol)
  "Returns t if SYMBOL is eq to a keyword symbol that can appear in a lambda list."
  (consp (member symbol '(&allow-other-keys &key &rest &aux &optional) :test #'eq)))

(defun get-keyword-symbol (&rest names)
  "Returns a symbol interned in the keyword package.
   NAME can be either a string or a symbol."
  (let ((capital-names (mapcar #'(lambda (name)
                                   (cond ((stringp name)
                                          (string-upcase name))
                                         ((symbolp name)
                                          (string-upcase (string name)))
                                         (:otherwise
                                          (format nil "~a" name))) )
                               names)))
    (setf capital-names (apply #'concatenate 'string capital-names))
    (intern capital-names :keyword)))

;; (defun get-specializers (spec-lambda-list)
;;   (mapcar #'cadr (parse-lambda-list-like-thing spec-lambda-list)))

(defun get-specializers (spec-lambda-list)
  (let ((specializers nil))
    (loop for arg in spec-lambda-list do
         (cond ((is-keyword? arg)
                (return nil))
               ((listp arg)
                (setf specializers (append specializers `(,(cadr arg)))))
               (:otherwise
                (setf specializers (append specializers `(,t))))))
    specializers))

(defun make-call-list (specialized-lambda-list)
  "Returns a list of variables names from a SPECIALIZED-LAMBDA-LIST, i.e., given the specialized-lambda-list:
  '((list smart-list) &key (fifo-queue? T) (initial-contents '()) (copy t))
  this list of variable names is returned:
  '(LIST :FIFO-QUEUE? FIFO-QUEUE? :INITIAL-CONTENTS INITIAL-CONTENTS :COPY COPY)"
  (let ((keyword nil))
    (mapcan (lambda (arg)
              (cond ((is-keyword? arg)
                     (setf keyword arg) nil)
                    ((eq keyword '&aux)
                     (if (listp arg)
                         `(,(get-keyword-symbol (car arg)) ,(car arg))
                         `(,(get-keyword-symbol arg) ,arg)))
                    ((eq keyword '&allow-other-keys)
                     nil)
                    ((eq keyword '&key)
                     (if (listp arg)
                         (if (listp (car arg))
                             (car arg)
                             `(,(get-keyword-symbol (car arg)) ,(car arg)))
                         `(,(get-keyword-symbol arg) ,arg)))
                    ((eq keyword '&rest)
                     `(,arg))
                    ((eq keyword '&optional)
                     (if (listp arg) `(,(car arg)) `(,arg)))
                    (:otherwise
                     (if (listp arg) `(,(car arg)) `(,arg))) ))
            specialized-lambda-list)))

(defun make-generic-function-lambda-list (specialized-lambda-list)
  "Returns a lambda-list suitable for a generic function definition from a SPECIALIZED-LAMBDA-LIST,
  i.e., given the specialized-lambda-list:
  '((list smart-list) &key (fifo-queue? T) (initial-contents '()) ((:copy-keyword copy) t))
  this list of variable names is returned:
  '(LIST &key FIFO-QUEUE? INITIAL-CONTENTS ((:COPY-KEYWORD COPY)) )"
  (let ((keyword nil))
    (mapcan (lambda (arg)
              (cond ((is-keyword? arg)
                     (setf keyword arg)
                     (when (or (eq arg '&optional) (eq arg '&rest) (eq arg '&key) (eq arg '&allow-other-keys))
                       `(,keyword)))
                    ((eq keyword '&aux)
                     '())
                    ((eq keyword '&allow-other-keys)
                     '())
                    ((eq keyword '&key)
                     (if (listp arg)
                         `(,(car arg))
                         `(,arg)))
                    ((eq keyword '&rest)
                     `(,arg))
                    ((eq keyword '&optional)
                     (if (listp arg) `(,(car arg)) `(,arg)))
                    (:otherwise
                     (if (listp arg) `(,(car arg)) `(,arg))) ))
            specialized-lambda-list)))

(defun remove-methods (generic-function methods)
  "Removes the list of method objects from the generic-function."
  (loop for method in methods do
       (remove-method generic-function method)))
