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

(defclass expr-add (expression)
  ((summands
    :reader summands
    :initarg :summands
    :documentation "List of expressions to be added.")))

(defclass polynomial-expr-add (expr-add polynomial-expression)
  ())

(defclass linear-expr-add (expr-add linear-expression)
  ())

(defclass quadratic-expr-add (expr-add quadratic-expression)
  ())

(defmethod print-object ((x expr-add) stream)
  (format stream "(+ ~{~a ~})"
          (summands x)))

(defmethod evaluate ((x expr-add) grounding &key &allow-other-keys)
  (apply '+ (mapcar (lambda (subexpr)
                      (evaluate subexpr grounding)) (summands x))))

(defmethod evaluateD ((x expr-add) dXi grounding &key &allow-other-keys )
  (apply '+ (mapcar (lambda (subexpr)
                      (evaluateD subexpr dXi grounding))
                    (summands x))))


(defun e+ (&rest summands)
  (when summands
    (let ((polynomial? t)
          (degree 0))
      (iterate (for summand in summands)
               (setf polynomial? (and polynomial?
                                      (polynomial? summand)))
               (when polynomial?
                 (setf degree (max degree (degree summand)))))
      ;; Determine what type to instantiate.
      (cond
        ((and polynomial? (= degree 0))
         (add-var-dependency! (make-instance 'constant-expression :value (apply #'+ (mapcar #'constant-expression-value summands)))
                              summands))
        ((and polynomial? (= degree 1))
         (add-var-dependency! (make-instance 'linear-expr-add :summands summands)
                              summands))
        ((and polynomial? (= degree 2))
         (add-var-dependency! (make-instance 'quadratic-expr-add :summands summands)
                              summands))
        (polynomial?
         (add-var-dependency! (make-instance 'polynomial-expr-add :summands summands :degree degree)
                              summands))
        (t
         (add-var-dependency! (make-instance 'expr-add :summands summands)
                              summands))))))
