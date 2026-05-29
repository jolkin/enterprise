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

(defun check-documentation (method-name)
  (flet ((print-documentation (method-name specializers documentation)
           (format t "Documentation for ~a ~a~%" method-name specializers)
           (format t "   ~a~%" documentation)  ))
    ;; print documentation for abstract classes
    (loop for abstract-class being the hash-values in *abstract-classes* do
         (loop for abstract-method in abstract-class do
              (with-slots (name spec-lambda-list documentation) abstract-method
                (when (eql name method-name)
                  (print-documentation method-name
                                       (get-specializers spec-lambda-list)
                                       documentation)))))
    ;; print documentation for implementations
    #+allegro
    (let ((method (symbol-function method-name)))
      (loop for method in (reverse (clos:generic-function-methods method)) do
           (print-documentation method-name
                                (mapcar #'class-name (mop:method-specializers method))
                                (documentation method 'function)) ))
    #-allegro
    (format t "Function check-documentation is not fully supported for this lisp runtime - It does not support printing documentation for all of the methods of generic-function ~a~%." method-name)))



(defun check-implementation (this-class &optional (abstract-class this-class))
  "Checks that THIS-CLASS implements all of the abstract-methods in the ABSTRACT-CLASS.
   THIS-CLASS and ABSTRACT-CLASS must both be symbols."
  ;; Perform the recursive implementation checking.
  ;; Skip the recursion if this class is of type base-class standard-object
  (when (and (not (eql abstract-class 'standard-object)))
    (multiple-value-bind (abstract-methods) (gethash abstract-class *abstract-classes* nil)
      ;; check this class method's
      (loop for abstract-method in abstract-methods do
           (with-slots (name qualifiers spec-lambda-list) abstract-method
             (let* ((generic-function (symbol-function name))
                    (specializers (get-specializers spec-lambda-list))
                    ;; replace the abstract class with the current class
                    (spec-sym (cons this-class (cdr specializers)))
                    ;; replace specializer symbols with their instances
                    (spec-class (mapcar (lambda (x) (find-class x)) spec-sym))
                    ;; the specific method for this-class
                    (specific-method (find-method generic-function qualifiers spec-class nil))
                    ;; applicable methods for this-class
                    (applicable-methods (closer-mop:compute-applicable-methods-using-classes generic-function spec-class))
                    ;; the most general class
                    (most-general-applicable-method-class t))
               (when applicable-methods
                 (setf most-general-applicable-method-class (class-name (first (closer-mop:method-specializers (car (last applicable-methods)))))))
               (unless specific-method
                 ;; when this class does not have a specific method defined for it,
                 ;; check if there is another applicable method that has a form.
                 (if (eql most-general-applicable-method-class t)
                     (warn "~a does not implement method ~a of abstract class ~a.~%"
                           this-class name (car specializers))))))))
    ;; loop over the superclasses and check if this-class implements the superclasses
    (loop for superclass in (closer-mop:class-direct-superclasses (find-class abstract-class)) do
         (check-implementation this-class (class-name superclass)))))
