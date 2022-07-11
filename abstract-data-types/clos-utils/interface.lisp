;;;; Copyright (c) 2013 Massachusetts Institute of Technology

;;;; This software may not be redistributed, and can only be retained and used
;;;; with the explicit written consent of the author, subject to the following
;;;; conditions:

;;;; The above copyright notice and this permission notice shall be included in
;;;; all copies or substantial portions of the Software.

;;;; This software may only be used for non-commercial, non-profit, research
;;;; activities.

;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESSED
;;;; OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;;; DEALINGS IN THE SOFTWARE.

;;;; Authors:
;;;;   David C. Wang

(in-package #:clos-utils)

(defvar *abstract-classes* (make-hash-table)
  "The global hashtable that maps abstract-class symbol names to a list of abstract methods.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; CLASS ABSTRACT-METHOD
;; This is the meta-object that represents "abstract methods".
;; An abstract-method is a method where:
;; * A body form is NOT required, in which case the use of the
;;   method results in the "unsupported-function" error.
;; * The FIRST specializer to the method is assumed to be the
;;   'abstract' class.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(defclass abstract-method ()
    ((name
      :initarg :name
      :documentation "The symbol name of the method")
     (qualifiers
      :initarg :qualifiers
      :documentation "A list of qualifiers for this method")
     (spec-lambda-list
      :initarg :spec-lambda-list
      :documentation "The specialized lambda list of this method")
     (documentation
      :initarg :documentation
      :documentation "The documentation for this abstract-method")
     (has-forms?
      :initarg :has-forms?
      :documentation "A boolean value indicating whether this method had a body.")))

(defmethod documentation ((abstract-method abstract-method) dummy)
  "Returns the documentation string for the abstract-method"
  (declare (ignore dummy))
  (with-slots (documentation) abstract-method documentation))

(defmethod equal-methods ((method1 abstract-method) (method2 abstract-method))
  "Returns t if METHOD1 and METHOD2 are both abstract-method objects, and...
   * have the same name
   * have the same qualifiers (:around, :before, ...)
   * have the same specializers.
   Returns nil, otherwise."
  (with-slots ((name1 name) (qual1 qualifiers) (lambda1 spec-lambda-list)) method1
    (with-slots ((name2 name) (qual2 qualifiers) (lambda2 spec-lambda-list)) method2
      (and (equal name1 name2)
           (equal qual1 qual2)
           (equal (get-specializers lambda1) (get-specializers lambda2))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; CLASS ABSTRACT-GENERIC-FUNCTION
;; Methods defined with "defmethod-abstract" are added to
;; an "abstract-generic-function", a meta-object extension
;; to the "standard-generic-function" meta-object typically used
;; to keep track of methods.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass abstract-generic-function (c2mop:standard-generic-function)
  ()
  (:metaclass closer-mop:funcallable-standard-class))

(defmethod no-applicable-method ((generic-function abstract-generic-function) &rest function-arguments)
  "Shadows the standard NO-APPLICABLE-METHOD method so so the UNSUPPORTED-FUNCTION error is thrown.
   This method, NO-APPLICABLE-METHOD, is called automatically when a method is called on arguments it
   does not support."
  (declare (ignore function-arguments))
  (error 'unsupported-function))

(defmethod no-next-method ((generic-function abstract-generic-function) (method standard-method) &rest args)
  "Shadows the standard NO-NEXT-METHOD method so the UNSUPPORTED-FUNCTION error is thrown.
   This method, NO-NEXT-METHOD, is called automatically by the method CALL-NEXT-METHOD,
   which can be used in the body of a method to invoke the next method in the method combination."
  (declare (ignore args))
  (error 'unsupported-function))

(defmacro defmethod-abstract (&rest rest)
  "Creates a method that must be implemented by all decendants of this class.
   Behaves exactly like defmethod except for the following ways:
   1. It IS okay to have a documentation string be the last argument to defmethod.
   2. Interfaces without forms (a body of code) will automatically use the form
      (error 'unsupported-function).
   3. This macro 'registers' the existance of this method as an interface."
  (multiple-value-bind (method-name qualifiers spec-lambda-list documentation declarations forms)
      (parse-defmethod rest :allow-doc-at-end t)
    (let ((list-documentation (if documentation (list documentation) nil))
          (lambda-list (make-generic-function-lambda-list spec-lambda-list))
          (abstract-class-name (cadar spec-lambda-list)) ;; we assume the name of the abstract class is the first specializer
          (has-forms? (not (null forms)))
          (method (gensym "METHOD-"))
          (condition-var (gensym "CONDITION-VAR-")))
      (declare (ignorable condition-var))
      `(handler-case
           (progn
             (unless (fboundp ',method-name)
               (defgeneric ,method-name ,lambda-list
                 (:generic-function-class abstract-generic-function)))
             (let ((,method (defmethod ,method-name ,@qualifiers ,spec-lambda-list ,@declarations ,@list-documentation ,@forms)))
               (pushnew (make-instance 'abstract-method
                                       :name ',method-name
                                       :qualifiers ',qualifiers
                                       :spec-lambda-list ',spec-lambda-list
                                       :documentation ,documentation
                                       :has-forms? ,has-forms?)
                        (gethash ',abstract-class-name *abstract-classes*)
                        :test #'equal-methods)
             ,(if has-forms?
                  method
                  `(progn (remove-method (symbol-function ',method-name) ,method) nil))))
         ;; #+sbcl (SB-KERNEL:REDEFINITION-WITH-DEFMETHOD () )
         ;; (condition (,condition-var) (error ,condition-var))
         (condition ())))))


;; (defun create-abstract-methods (generic-function)
;;   "Creates all of the abstract-methods for this generic function."
;;   (let ((created-methods nil))
;;  (loop for abstract-class being the hash-values in *abstract-classes* do
;;       (loop for abstract-method in abstract-class do
;;            (with-slots ((method-name name) qualifiers spec-lambda-list documentation has-forms?) abstract-method
;;              (when (and (eq generic-function (symbol-function method-name))
;;                         (not has-forms?))
;;                ;; create the methods
;;                (push
;;                 (eval `(defmethod ,method-name ,@qualifiers ,spec-lambda-list ,documentation (error 'unsupported-function)))
;;                 created-methods)  ))
;;            )) ;; double loops
;;  created-methods))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; CONVENIENCE METHODS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun compute-abstract-class-inheritance-table ()
  "Returns a hashtable, in which each key is a symbol name of a class,
   and the values are a list of superclasses for that class."
  (let ((inheritance-table (make-hash-table)))
    (loop for abstract-class-name being the hash-keys in *abstract-classes* do
         (setf (gethash abstract-class-name inheritance-table)
               (mapcar #'class-name (closer-mop:class-direct-superclasses (find-class abstract-class-name)))))
    inheritance-table))

(defun compute-abstract-method-implementation-table ()
  "Returns a hashtable, in which the keys are the symbol names of methods,
   and the values are a list of abstract classes which have that abstract-method
   in no particular order."
  (let ((method-table (make-hash-table)))
    (loop for abstract-class-name being the hash-keys in *abstract-classes*
       using (hash-value abstract-methods) do
         (loop for abstract-method in abstract-methods do
              (pushnew abstract-class-name
                       (gethash (with-slots (name) abstract-method name) method-table)  )))
    method-table))
