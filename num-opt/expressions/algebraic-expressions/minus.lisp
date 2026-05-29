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

(defclass expr-sub (expression)
  ((arguments
    :reader arguments
    :initarg :arguments))
   (:documentation "A subtraction (or negation) expression."))

(defclass polynomial-expr-sub (expr-sub polynomial-expression)
  ())

(defclass linear-expr-sub (expr-sub linear-expression)
  ())

(defclass quadratic-expr-sub (expr-sub quadratic-expression)
  ())

(defmethod print-object ((x expr-sub) stream)
  (format stream "(- ~{~a~})"
          (arguments x)))

(defmethod evaluate ((x expr-sub) grounding &key &allow-other-keys)
  (flet ((eval-sub-expr (arg) (evaluate arg grounding)))
    ;; Note: would like to change this to reduce in the future, but
    ;; would then need to specially handle the case of a single
    ;; argument. -etimmons
    (apply #'- (mapcar #'eval-sub-expr (arguments x)))))

(defmethod evaluateD ((x expr-sub) dXi grounding &key &allow-other-keys)
  (flet ((eval-sub-d (arg) (evaluateD arg dxi grounding)))
    ;; Note: would like to change this to reduce in the future, but
    ;; would then need to specially handle the case of a single
    ;; argument. -etimmons
    (apply #'- (mapcar #'eval-sub-d (arguments x)))))

(defun e- (&rest arguments)
  (when arguments
    (let ((polynomial? t)
          (degree 0))
      (iterate (for argument in arguments)
               (setf polynomial? (and polynomial?
                                      (polynomial? argument)))
               (when polynomial?
                 (setf degree (max degree (degree argument)))))
      ;; Determine what type to instantiate.
      (cond
        ((and polynomial? (= degree 0))
         (add-var-dependency! (make-instance 'constant-expression :value (apply #'- (mapcar #'constant-expression-value arguments)))
                              arguments))
        ((and polynomial? (= degree 1))
         (add-var-dependency! (make-instance 'linear-expr-sub :arguments arguments)
                              arguments))
        ((and polynomial? (= degree 2))
         (add-var-dependency! (make-instance 'quadratic-expr-sub :arguments arguments)
                              arguments))
        (polynomial?
         (add-var-dependency! (make-instance 'polynomial-expr-sub :arguments arguments :degree degree)
                              arguments))
        (t
         (add-var-dependency! (make-instance 'expr-sub :arguments arguments)
                              arguments))))))
