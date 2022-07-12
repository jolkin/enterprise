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

(defclass expr-expt (expression)
  ((base
    :reader base
    :initarg :base)
   (exponent
    :reader exponent
    :initarg :exponent))
  (:documentation "base expr to the exponent."))

(defclass polynomial-expr-expt (expr-expt polynomial-expression)
  ())

(defclass linear-expr-expt (expr-expt linear-expression)
  ())

(defclass quadratic-expr-expt (expr-expt quadratic-expression)
  ())

(defmethod print-object ((x expr-expt) stream)
  (format stream "(expt ~a ~a)"
          (base x)
          (exponent x)))

(defmethod evaluate ((x expr-expt) grounding &key &allow-other-keys)
  (expt (evaluate (base x) grounding)
        (evaluate (exponent x) grounding)))

(defmethod evaluateD ((x expr-expt) dXi grounding &key &allow-other-keys )
  "Derivative calculated as https://www.wolframalpha.com/input/?i=%28f%28x%29%5Eg%28x%29%29%27"
  (with-slots (base exponent) x
    ;; For now, assume we only want the real part of this. This needs
    ;; to be made more robust in the future.
    (realpart (* (evaluate x grounding)
                 (+ (* (evaluateD exponent dXi grounding)
                       (log (evaluate base grounding)))
                    (* (evaluate exponent grounding)
                       (evaluateD base dXi grounding)
                       (/ 1 (evaluate base grounding))))))))



(defun eexpt (base exponent)
  (let ((polynomial? t)
        (degree 0))
    ;; This is a polynomial iff the exponent is a non-negative
    ;; integer. and the base is a polynomial.
    (setf polynomial? (and (polynomial? base)
                           (numberp exponent)
                           (not (minusp exponent))
                           (integerp exponent)))
    (when polynomial?
      (setf degree (+ (degree base) exponent)))
    ;; Determine what type to instantiate.
    (cond
      ((and polynomial? (= degree 0))
       (add-var-dependency! (make-instance 'constant-expression :value (expt (constant-expression-value base) (constant-expression-value exponent)))
                            (list base exponent)))
      ((and polynomial? (= degree 1))
       (add-var-dependency! (make-instance 'linear-expr-expt :base base :exponent exponent)
                            (list base exponent)))
      ((and polynomial? (= degree 2))
       (add-var-dependency! (make-instance 'quadratic-expr-expt :base base :exponent exponent)
                            (list base exponent)))
      (polynomial?
       (add-var-dependency! (make-instance 'polynomial-expr-expt :base base :exponent exponent :degree degree)
                            (list base exponent)))
      (t
       (add-var-dependency! (make-instance 'expr-expt :base base :exponent exponent)
                            (list base exponent))))))

(defun eexp (exponent)
  (eexpt (exp 1) exponent))
