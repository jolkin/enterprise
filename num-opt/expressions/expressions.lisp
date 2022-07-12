;;;; Copyright (c) 2014 Massachusetts Institute of Technology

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
;;;;   Enrique Fernandez, Eric Timmons, Andrew Wang

(in-package :num-opt/expressions)

(defclass expression ()
  ((name
    :initarg :name
    :initform (gensym "EXPR-")
    :reader name
    :documentation "The name of this variable.")
   (var-dependency
    :initarg :var-dependency
    :initform (make-hash-table)
    :documentation "Hash-table keys: expr-var instances to values
    t/nil. If expr-var appears in keys, the expression depends on the
    variable. Useful to find derivatives."))
  (:documentation "A general expression. This class is virtual and
  shouldn't be instantiated directly."))

(defclass polynomial-expression (expression)
  ((degree
    :initarg :degree
    :reader degree))
  (:documentation "An expression where every variable has a positive,
non-fractional exponent."))

(defmethod degree ((expr number))
  0)

(defmethod polynomial? (expr)
  (declare (ignore expr))
  nil)

(defmethod polynomial? ((expr polynomial-expression))
  t)

(defmethod polynomial? ((expr number))
  t)

(defclass quadratic-expression (polynomial-expression)
  ((degree
    :initform 2))
  (:documentation "Represents a quadratic expression."))

(defclass linear-expression (polynomial-expression)
  ((degree
    :initform 1))
  (:documentation "Represents a linear expression."))

(defclass constant-expression (polynomial-expression)
  ((value
    :initarg :value
    :initform 0
    :reader constant-expression-value
    :documentation "The value of this expression.")
   (degree
    :initform 0))
  (:documentation "Represents an expression that always has a constant
value."))

(declaim (inline constant-expression?))
(defun constant-expression? (expression)
  (or (typep expression 'constant-expression)
      (numberp expression)))

(defmethod constant-expression-value ((constant-expression number))
  constant-expression)


(defmethod print-object ((x expression) stream)
  (format stream "<ABSTRACT-EXPRESSION>"))

(defmethod print-object ((x constant-expression) stream)
  (format stream "<CONSTANT-EXPRESSION ~a>" (constant-expression-value x)))


(defgeneric evaluate (expr grounding &key &allow-other-keys )
  (:documentation "Evaluate the expression recursively. Need to
  specify a grounding that will be used to map variable instances to
  values. `GROUNDING` must respond to `VALUE-OF-VARIABLE`."))

(defmethod evaluate ((x number) grounding &key &allow-other-keys)
  "Numbers are evaluated as themselves."
  (declare (ignore grounding))
  x)

(defmethod evaluate ((x constant-expression) grounding &key &allow-other-keys)
  "Numbers are evaluated as themselves."
  (declare (ignore grounding))
  (constant-expression-value x))


(defgeneric evaluateD (expr dXi grounding &key &allow-other-keys )
  (:documentation "Evaluate the derivative of the expression with
  respect to dXi, evaluated with the provided grounding."))

(defmethod evaluateD :around ((expr expression) dXi grounding &key &allow-other-keys )
  "See if dXi is in the dependencies of expr. If it is, call the more
specific evaluateD method. Otherwise, just return 0."
  (declare (ignore grounding))

  (if (gethash dXi
               (get-var-dependency expr))
      ;; Expression depends on the variable
      (call-next-method)
      ;; Expression doesn't depend on the variable
      0.00))

(defmethod evaluateD ((x number) dXi grounding &key &allow-other-keys )
  (declare (ignore dXi grounding))
  0.00)

(defmethod evaluateD ((x constant-expression) dXi grounding &key &allow-other-keys )
  (declare (ignore dXi grounding))
  0.00)



(defmethod add-var-dependency! ((expr expression) expr-list)
  "Populates the var dependency of the expr by adding the var
dependencies of each of the expressions in expr-list.
 Returns expr at the end, so that it can be easily used."
  (with-slots ((this-var-dep var-dependency)) expr
    ;; Iterate through the list of hash-table var-dependencies
    (mapcar (lambda (sub-var-dep)
              ;; Iterate through each var-dependency hash-table.
              ;; Add each var to this expression var-dependency
              (maphash (lambda (depended-var presentp)
                         (when presentp
                           (setf (gethash depended-var
                                          this-var-dep)
                                 t)))
                       sub-var-dep))

            ;; Extract a list of var-dependencies of each sub expression in expr-list
            ;; (each of those var-dependencies is a hash-table)
            (mapcar (lambda (subexpr)
                      (get-var-dependency subexpr))
                    expr-list)))
  expr)

(defmethod print-var-dependency ((x expression))
  (format nil "~{~a ~}"
          (loop for key being the hash-key of (get-var-dependency x)
             collect key)))



(defmethod get-var-dependency ((expr expression))
  "Retrieves the list of vars the expression depends on (as a
hash-table). In general, it just returns the slot
var-dependency. Variables override this method to return themselves."
  (slot-value expr
              'var-dependency))


(defmethod get-var-dependency ((x number))
  "The variable dependency of a number is an empty hash-table"
  (make-hash-table))
