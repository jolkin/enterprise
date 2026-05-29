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

(defclass expr-var (polynomial-expression)
  ((name
    :initarg :name
    :initform (gensym "EXPR-VAR-")
    :reader name
    :documentation "The name of this variable.")
   (degree
    :initform 1))
  (:documentation "A expression variable."))

(defmethod print-object ((x expr-var) stream)
  (format stream "<EXPR-VAR:~a>"
          (name x)))

(defmethod evaluate ((x expr-var) grounding &key &allow-other-keys)
  (value-of-variable x grounding))

(defmethod evaluateD ((var expr-var) dXi grounding &key &allow-other-keys )
  "Return the value of the variable. No need to check if dXi is var
since the :before method of evaluateD already does that."
  (declare (ignore lookup grounding))
  (if (eql dXi var)
      1.0
      (error "dXi should be var if the :before method works correctly.")))

(defun make-variable (&key (name nil name-p))
  (unless name-p
    (setf name (gensym "EXPR-VAR-")))
  (make-instance 'expr-var :name name))


(defmethod get-var-dependency ((var expr-var))
  "Creates an returns hash-table with (key:own reference, value:t)"
  (let ((var-dep (make-hash-table)))
    (setf (gethash var var-dep)
          t)
    var-dep))
