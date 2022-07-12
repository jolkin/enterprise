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

(defclass expr-div (expression)
  ((exprs
    :reader exprs
    :initarg :exprs))
   (:documentation "Division."))

(defclass polynomial-expr-div (expr-div polynomial-expression)
  ())

(defclass linear-expr-div (expr-div linear-expression)
  ())

(defclass quadratic-expr-div (expr-div quadratic-expression)
  ())

(defmethod print-object ((x expr-div) stream)
  (format stream "(/ ~{~a~^ ~})"
          (exprs x)))

(defmethod evaluate ((x expr-div) grounding &key &allow-other-keys)
  (flet ((eval-sub-expr (arg) (evaluate arg grounding)))
    (apply #'/ (mapcar #'eval-sub-expr (exprs x)))))

(defmethod evaluateD ((x expr-div) dXi grounding &key &allow-other-keys)
  (flet ((eval-sub-d (arg) (evaluateD arg dxi grounding)))
    (with-slots (exprs) x
      (if (null (rest exprs))
          ;; If there is only one expression, then X corresponds to
          ;; the inverse of it.
          (- (/ (eval-sub-d (first exprs))
                (expt (evaluate (first exprs) grounding)
                      2)))
          ;; Otherwise, we need to take derivative of first / (second
          ;; * third * fourth * ...). ugh.
          (let* ((denominator-expression (apply #'e* (rest exprs)))
                 (denominator-eval (evaluate denominator-expression grounding)))
            (/ (- (* (eval-sub-d (first exprs))
                     denominator-eval)
                  (* (eval-sub-d denominator-expression)
                     (evaluate (first exprs) grounding)))
               (expt denominator-eval 2)))))))

(defun e/ (&rest factors)
  (when factors
    (let ((polynomial? t)
          (degree 0))
      (setf polynomial? (or
                         ;; First factor polynomial, there are more
                         ;; than 1 factors, and the rest are constant
                         (and (polynomial? (first factors))
                              (rest factors)
                              (every #'constant-expression? (rest factors)))
                         ;; All factors are constant
                         (every #'constant-expression? factors)))
      (when polynomial?
        (setf degree (degree (first factors))))
      ;; Determine what type to instantiate.
      (cond
        ((and polynomial? (= degree 0))
         (add-var-dependency! (make-instance 'constant-expression :value (apply #'/ (mapcar #'constant-expression-value factors)))
                              factors))
        ((and polynomial? (= degree 1))
         (add-var-dependency! (make-instance 'linear-expr-div :exprs factors)
                              factors))
        ((and polynomial? (= degree 2))
         (add-var-dependency! (make-instance 'quadratic-expr-div :exprs factors)
                              factors))
        (polynomial?
         (add-var-dependency! (make-instance 'polynomial-expr-div :exprs factors :degree degree)
                              factors))
        (t
         (add-var-dependency! (make-instance 'expr-div :exprs factors)
                              factors))))))
