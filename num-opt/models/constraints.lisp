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

(defclass num-opt-constraint (event-publisher)
  ((name
    :initarg :name
    :initform (gensym "CONSTRAINT")
    :reader name
    :documentation "The name of this constraint."))
  (:documentation "The base class of all constraints. Only provides a name field."))

(defclass standard-constraint (num-opt-constraint)
  ((equality?
    :initform nil
    :reader equality?
    :documentation "t if the constraint is an equality constraint. In that case
    lb == ub should hold.")

   (lower-bound
    :initarg :lower-bound
    :initform float:double-float-negative-infinity
    :reader lower-bound
    :documentation
    "The lower bound of this constraint. Defaults to a double float, negative
infinity.")

   (upper-bound
    :initarg :upper-bound
    :initform float:double-float-positive-infinity
    :reader upper-bound
    :documentation
    "The upper bound of this constraint. Defaults to a double float, positive
infinity."))

  (:documentation "A \"standard\" constraint is one that computes some numeric
  function of the involved variables and asserts that the result must be between
  LOWER-BOUND and UPPER-BOUND."))

(defmethod initialize-instance :after ((c standard-constraint)
                                       &rest initargs
                                       &key equal
                                         (lower-bound float:double-float-negative-infinity lower-bound-p)
                                         (upper-bound float:double-float-positive-infinity upper-bound-p))
  "Handle setting the bounds appropriately."
  (declare (ignore lower-bound upper-bound))
  ;; Make sure that equal, lower-bound, and upper-bound are consistent.
  (assert (not (or (and equal lower-bound-p)
                   (and equal upper-bound-p)))
          () "You cannot provide both EQUAL and LOWER-BOUND or UPPER-BOUND.")
  (when equal
    (setf (slot-value c 'equality?) t
          (slot-value c 'lower-bound) equal
          (slot-value c 'upper-bound) equal)))

(defclass linear-constraint (standard-constraint)
  ((coeff-map
    :initform (make-hash-table :test #'eq)
    :reader coeff-map))
  (:documentation "A standard constraint (with lower and upper bounds) that is
  linear."))

(defmethod print-object ((constraint linear-constraint) stream)
  (format stream "<Linear constraint:~%")
  (loop :for key :being :the hash-keys :in (coeff-map constraint)
     :using (hash-value val)
     :if (not (equal val 0))
     :do (format stream "+ ~A ~A " val key))
  (format stream "~% >= ~A~%" (lower-bound constraint))
  (format stream "~% <= ~A>" (upper-bound constraint)))

(defmethod linear-coefficient ((constraint linear-constraint) variable)
  (gethash variable (coeff-map constraint) 0))

(defmethod (setf linear-coefficient) (new-value (constraint linear-constraint) variable)
  (setf (gethash variable (coeff-map constraint)) new-value))

(defmethod linear-coefficient-map ((constraint linear-constraint))
  (coeff-map constraint))

(defclass quadratic-constraint (linear-constraint)
  ((quadratic-coeff-map
    :initform (make-hash-table :test #'equal)
    :reader quad-coeff-map))
  (:documentation "An objective constraint with quadratic and linear parts. These constraints are f(x) <= ub or f(x) >= lb. By default it is type ub and ub=0."))

(defmethod initialize-instance :after ((c quadratic-constraint)
                                       &rest initargs
                                       &key
                                         (lower-bound float:double-float-negative-infinity lower-bound-p)
                                         (upper-bound 0 upper-bound-p))
  "Handle initialization of quadratic constraint appropriately"

  (declare (ignore lower-bound upper-bound initargs))

  (when (and lower-bound-p upper-bound-p)
    (error "You can only specify lower bound or upper bound for a quadratic constraint, not both."))

  (when lower-bound-p
    (setf (slot-value c 'upper-bound) float:double-float-positive-infinity)))


(defmethod quadratic-coefficient ((constraint quadratic-constraint) variable1 variable2)
  "Return the coefficient for var1*var2. Check (var1 var2) order first
and then (var2 var1) if the other is not present as we only store one
order for a pair of variables."
  (multiple-value-bind (coeff order12-present?)
      (gethash (cons variable1 variable2) (quad-coeff-map constraint))
    (if order12-present?
        coeff
        ;; Order12 not present, check order21 and return 0 if not present either
        (gethash (cons variable2 variable1) (quad-coeff-map constraint) 0))))

(defmethod (setf quadratic-coefficient) (new-value (constraint quadratic-constraint) variable1 variable2)
  ;; Only consider one order (var1 var2), as we want to be able to
  ;; iterate through the quadratic terms just once. Check if (var2
  ;; var1) was present and delete if necessary.
  (remhash (cons variable2 variable1) (quad-coeff-map constraint))
  (setf (gethash (cons variable1 variable2) (quad-coeff-map constraint)) new-value)
  new-value)

(defmethod quadratic-coefficient-map ((constraint quadratic-constraint))
  (quad-coeff-map constraint))


(defclass expression-constraint (standard-constraint)
  ((expression
    :initarg :expression
    :initform (error "Need to provide an expression for this constraint.")
    :reader expression
    :documentation "An expression that defines the constraint as lb <= expression <= ub"))
  (:documentation "A standard constraint that uses an arbitrary expression (from
  the expressions package) to model the relation between the variables in its
  scope."))

(defmethod print-object ((x expression-constraint) stream)
  (with-slots (name expression lower-bound upper-bound equality?) x
    (format stream "<OPTIMIZATION-CONSTRAINT NAME:~a EXPR:~a LB:~a UB:~a EQL?:~a>"
            name
            expression
            lower-bound
            upper-bound
            equality?)))

(defclass indicator-constraint (linear-constraint)
  ((indicator-variable
    :initarg :indicator-variable
    :reader indicator-variable
    :documentation "An indicator variable that signals whether the constraint should hold.")
   (complemented
    :initarg :complemented
    :initform nil
    :reader complemented
    :documentation "A boolean that is true if the constraint holds if indicator-variable is 1, and false in the opposite case."))
  (:documentation "A linear constraint that can be turned on or off dependent on the value of an indicator variable. The consraint can be of equality, <=, or >= form."))

(defmethod initialize-instance :after ((c indicator-constraint)
                                       &rest initargs
                                       &key
                                         indicator-variable
                                         complemented
                                         equal
                                         (lower-bound float:double-float-negative-infinity lower-bound-p)
                                         (upper-bound float:double-float-positive-infinity upper-bound-p))
  "Handle initialization of indicator constraint appropriately"

  (declare (ignore lower-bound upper-bound initargs))

  (check-type indicator-variable (or binary-variable null)
              "an instance of a num-opt binary variable")

  (check-type complemented boolean
              "a boolean value")

  (assert (not (or (and equal lower-bound-p)
                   (and equal upper-bound-p)))
          () "You cannot provide both EQUAL and LOWER-BOUND or UPPER-BOUND.")
  (when equal
    (setf (slot-value c 'equality?) t
          (slot-value c 'lower-bound) equal
          (slot-value c 'upper-bound) equal))

  (when (and (and lower-bound-p upper-bound-p)
             (not (equalp lower-bound upper-bound)))
    (error "You can only specify lower bound and upper bound for a indicator constraint if they are equalp."))
  ;;This is only due to limitations imposed by the way CPLEX implements indicator constraints. Can be modified in the
  ;;future to handle the case of unequal bounds.

  (when (and (not equal)
             (equalp lower-bound upper-bound))
    (setf (slot-value c 'equality?) t
          (slot-value c 'lower-bound) (float lower-bound 0.0)
          (slot-value c 'upper-bound) (float lower-bound 0.0))))

(defmethod (setf indicator-variable) ((new-value binary-variable) (constraint indicator-constraint))
  (setf (slot-value constraint 'indicator-variable) new-value))

(defmethod (setf complemented) (new-value (constraint indicator-constraint))
  (check-type new-value boolean "a boolean value")
  (setf (slot-value constraint 'complemented) new-value))
