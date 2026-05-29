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

(defclass expr-prod (expression)
  ((factors
   :reader factors
   :initarg :factors
   :documentation "List of expressions to be multiplied.")))

(defclass polynomial-expr-prod (expr-prod polynomial-expression)
  ())

(defclass linear-expr-prod (expr-prod linear-expression)
  ())

(defclass quadratic-expr-prod (expr-prod quadratic-expression)
  ())

(defmethod print-object ((x expr-prod) stream)
  (format stream "(* ~{~a ~})"
          (factors x)))

(defmethod evaluate ((x expr-prod) grounding &key &allow-other-keys)
  (apply '* (mapcar (lambda (x)
                      (evaluate x grounding)) (factors x))))

(defmethod evaluateD ((x expr-prod) dXi grounding &key &allow-other-keys )
  (if (eql (length (factors x))
           1)
      ;; Only one factor
      (evaluateD (first (factors x)) dXi grounding)

      ;; Two or more factors
      (let ((firstFactor (first (factors x)))
            (others (apply 'e* (cdr (factors x)))))
        (+ (* (evaluateD firstFactor dXi grounding)
              (evaluate others grounding))
           (* (evaluate firstFactor grounding)
              (evaluateD others dXi grounding))))))

(defun e* (&rest factors)
  (when factors
    (let ((polynomial? t)
          (degree 0))
      (iterate (for factor in factors)
               (setf polynomial? (and polynomial?
                                      (polynomial? factor)))
               ;; The degree of a multiplicative term is the sum of
               ;; the degrees of its factors.
               (when polynomial?
                 (incf degree (degree factor))))
      ;; Determine what type to instantiate.
      (cond
        ((and polynomial? (= degree 0))
         (add-var-dependency! (make-instance 'constant-expression :value (apply #'* (mapcar #'constant-expression-value factors)))
                              factors))
        ((and polynomial? (= degree 1))
         (add-var-dependency! (make-instance 'linear-expr-prod :factors factors)
                              factors))
        ((and polynomial? (= degree 2))
         (add-var-dependency! (make-instance 'quadratic-expr-prod :factors factors)
                              factors))
        (polynomial?
         (add-var-dependency! (make-instance 'polynomial-expr-prod :factors factors :degree degree)
                              factors))
        (t
         (add-var-dependency! (make-instance 'expr-prod :factors factors)
                              factors))))))
