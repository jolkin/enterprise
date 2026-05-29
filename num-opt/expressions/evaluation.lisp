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

(defclass variable-grounding ()
  ()
  (:documentation "A data structure that responds to
`VALUE-OF-VARIABLE`. It allows the evaluation mechanisms of the
expression package to map variables to values."))

(define-condition unknown-variable-value ()
  ((variable
    :initarg :variable)
   (grounding
    :initarg :grounding))
  (:documentation "A condition signalled when a variable's value
cannot be determined."))

(defgeneric value-of-variable (variable grounding)
  (:documentation "=> number

Given a variable and a grounding data structure, return the value of
the variable implied by the grounding.

Signals the condition `UNKOWN-VARIABLE-VALUE` if the value of the
variable cannot be determined."))

(defclass hash-table-grounding (variable-grounding)
  ((ht
    :initarg :ht)
   (key
    :initarg :key))
  (:documentation "Grounds variables to values using a hash-table."))

(defun make-hash-table-grounding (ht &key (key #'identity))
  "=> hash-table-grounding object

Returns a variable grounding that maps every variable to a
value. `KEY` is an optional function that is applied to the variables
before looking up in the hash table."
  (make-instance 'hash-table-grounding :ht ht :key key))

(defmethod value-of-variable :around (variable grounding)
  "Establish a restart to just use a value if the value of a variable
cannot be determined."
  (declare (ignore variable grounding))
  (restart-case (call-next-method)
    (use-value (value) value)))

(defmethod value-of-variable (variable (grounding hash-table-grounding))
  "Apply the key and look up the value of the variable in the hash
table."
  (with-slots (ht key) grounding
    (multiple-value-bind (val present?)
        (gethash (funcall key variable) ht)
      (if present?
          val
          (error 'unknown-variable-value :grounding grounding :variable variable)))))
