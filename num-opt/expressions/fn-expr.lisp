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

(defclass expr-fun (expression)
  ((fn-handle
   :reader fn-handle
   :initarg :fn-handle
   :documentation "Handle to the function to be evaluated.")
   (arguments
    :reader arguments
    :initarg :arguments
    :documentation "A list of arguments to be passed to the
    function (expressions or numbers)")
   (derivatives
    :reader derivatives
    :initarg nil
    :documentation "A list of expressions for the derivatives of the
    function. The list should be ordered, being df/d(arg1) the first
    element and df/d(argn) the nth element. When building the
    derivatives, USE the arguments as inputs!")
   (repr-string
    :reader repr-string
    :initarg :repr-string
    :initform "EXPR-FN"
    :documentation "Representation string for this generic function."))
  (:documentation "This class represents an arbitrary function expression."))


(defmethod print-object ((x expr-fun) stream)
  (format stream "(~a ~{~a ~})"
          (repr-string x)
          (arguments x)))

(defmethod evaluate ((x expr-fun) grounding &key &allow-other-keys)
  (apply (fn-handle x)
         (mapcar (lambda (x)
                   (evaluate x grounding)) (arguments x))))

(defmethod evaluateD ((x expr-fun) dXi grounding &key &allow-other-keys)
  "Applies the chain rule to compute the derivatives of an arbitrary
function. The derivatives with respect to each argument need to be
specified IN THE SAME ORDER that the arguments."
  (if (not (derivatives x))
      ;; Derivatives not provided
      (error "Arbitrary expr-fn not specified with derivatives. Can't compute the derivative.")

      ;; Else, derivatives provided
      ;; df/dxi = df/darg1 darg1/dxi + df/arg2 darg2/dxi + ...
      (apply '+
             (loop for argi in (arguments x)
                for deri in (derivatives x)
                collect (* (evaluate deri grounding)
                           (evaluateD argi dXi grounding))))))


(defun efun (fn-handle &rest arguments)
  (add-var-dependency!
   (make-instance 'expr-fun
                  :fn-handle fn-handle
                  ;;:repr-string repr-string
                  :arguments arguments)
   arguments))

(defun enormal (x &key (mu 0.0) (var 1.0))
  (let ((expr
         (efun (lambda (x mu var)
                 (* (/ 1
                       (sqrt (* 2 pi var)))
                    (exp (- (/
                             (expt (- x mu)
                                   2)
                             (* 2 var))))))
               x mu var)))
    (setf (slot-value expr 'repr-string)
          "NORMAL")
    expr))

(defun ecdf (distribution variable)
  (let ((cdf-expression (efun (cdf distribution) variable))
        (pdf-expression (efun (pdf distribution) variable)))
    (setf (slot-value cdf-expression 'derivatives)
          (list pdf-expression))
    (setf (slot-value cdf-expression 'repr-string)
          "CDF")
    cdf-expression))
