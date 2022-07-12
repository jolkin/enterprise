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

(in-package :num-opt/models)

;;; This is named %objective so it isn't exported along with the objective slot
;;; of the problem description.
(defclass %objective (event-publisher)
  ((maximize?
    :initarg :maximize?
    :initform t
    :reader maximize?
    :documentation "T if the problem should maximize the objective.")))

(defclass linear-objective (%objective)
  ((coeff-map
    :initform (make-hash-table :test #'eq)
    :reader coeff-map))
  (:documentation "A linear objective function."))

(defmethod linear-coefficient ((objective linear-objective) variable)
  (nth-value 0 (gethash variable (coeff-map objective) 0)))

(defmethod (setf linear-coefficient) (new-value (constraint linear-objective) variable)
  (setf (gethash variable (coeff-map constraint)) new-value))

(defclass quadratic-objective (linear-objective)
  ((quadratic-coeff-map
    :initform (make-hash-table :test #'equal)
    :reader quad-coeff-map))
  (:documentation "An objective function with quadratic and linear parts."))

(defmethod quadratic-coefficient ((objective quadratic-objective) variable1 variable2)
  "Return the coefficient for var1*var2. Check (var1 var2) order first
and then (var2 var1) if the other is not present as we only store one
order for a pair of variables."
  (multiple-value-bind (coeff order12-present?)
      (gethash (cons variable1 variable2) (quad-coeff-map objective))
    (if order12-present?
        coeff
        ;; Order12 not present, check order21 and return 0 if not present either
        (gethash (cons variable2 variable1) (quad-coeff-map objective) 0))))

(defmethod (setf quadratic-coefficient) (new-value (objective quadratic-objective) variable1 variable2)
  ;; Only consider one order (var1 var2), as we want to be able to
  ;; iterate through the quadratic terms just once. Check if (var2
  ;; var1) was present and delete if necessary.
  (remhash (cons variable2 variable1) (quad-coeff-map objective))
  (setf (gethash (cons variable1 variable2) (quad-coeff-map objective)) new-value)
  new-value)

(defmethod quadratic-coefficient-map ((objective quadratic-objective))
  (quad-coeff-map objective))

(defclass expression-objective (%objective)
  ((expression
    :initarg :expression
    :reader expression
    :initform (error "Need to provide an expression for this objective.")))
  (:documentation "An objective that is expressed using an arbitrary expression
  from the expressions package."))

(defmethod print-object ((x expression-objective) stream)
  (with-slots (expression maximize?) x
    (print-unreadable-object (x stream :type t)
      (format stream "~:[MAXIMIZE~;MINIMIZE~]: ~a" maximize? expression))))
