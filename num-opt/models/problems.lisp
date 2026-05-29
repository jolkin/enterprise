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

(in-package :num-opt/models)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;                                                                          ;;;
;;; The root problem definition                                              ;;;
;;;                                                                          ;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(defclass num-opt-problem ()
  ((name
    :initarg :name
    :initform (gensym "PROBLEM")
    :reader name
    :documentation "The name given to this optimization problem.")

   (variables
    :initform nil
    :reader variables
    :accessor %variables
    :documentation "A list of VARIABLEs in this optimization
                    problem. This list is not guaranteed to be in any
                    specific order.")

   (number-of-variables
    :initform 0
    :reader number-of-variables
    :accessor %number-of-variables
    :documentation "The number of variables in the problem.")

   (variables-ht
    :initform (make-hash-table :test #'equal)
    :reader variables-ht
    :documentation "A hash table of the variables hashed by name.")

   (objective
    :initform nil
    :accessor objective
    :documentation "The objective of this optimization problem.")

   (number-of-constraints
    :initform 0
    :reader number-of-constraints
    :accessor %number-of-constraints
    :documentation "The number of constraints in the problem.")

   (constraints
    :initform nil
    :reader constraints
    :accessor %constraints
    :documentation "List of CONSTRAINTs used in the problem. This list is not
                    guaranteed to be in any specific order.")

   (constraints-ht
    :initform (make-hash-table :test #'equal)
    :reader constraints-ht
    :documentation "A hash table of the constraints hashed by name."))

  (:documentation "An instance of an optimization problem."))

(defmacro do-variables ((var problem &optional output) &body body)
  `(dolist (,var (variables ,problem) ,output)
     ,@body))

(defun add-variable! (problem variable)
  "Add VARIABLE to PROBLEM."
  ;; Add the variable to the list of all variables.
  (push variable (%variables problem))
  (incf (%number-of-variables problem))
  variable)

(defmacro do-constraints ((constraint problem &optional output) &body body)
  `(dolist (,constraint (constraints ,problem) ,output)
     ,@body))

(defun add-constraint! (problem constraint)
  "Add CONSTRAINT to PROBLEM."
  ;; Add the constraint to the list of all constraints.
  (push constraint (%constraints problem))
  (incf (%number-of-constraints problem))
  constraint)

(defmethod print-object ((x num-opt-problem) stream)
  (format stream "<OPTIMIZATION PROBLEM: ~a ~%VARIABLES:~a~%CONSTRAINTS:~a~%>"
          (slot-value x 'name)
          (slot-value x 'variables)
          (slot-value x 'constraints)))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Deprecated functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun-deprecated
    (make-num-opt-problem "Use (MAKE-INSTANCE 'NUM-OPT-PROBLEM) instead.")
    (&key (name nil name-p))
  "=> new `OPTIMIZATION-PROBLEM` instance

Create a new optimization problem with an optional name."
  (if name-p
      (make-instance 'num-opt-problem :name name)
      (make-instance 'num-opt-problem)))

(defun-deprecated
    (add-continuous-variable! "Use (ADD-VARIABLE! PROBLEM (MAKE-INSTANCE 'CONTINUOUS-VAR)) instead.")
    (problem &key (name (gensym "CONTINUOUS-VARIABLE")) (ub :infinity) (lb :-infinity))
  "=> new `CONTINUOUS-VARIABLE` object or nil

Sugar for adding a constructing a new continuous variable and adding
it to an optimization problem.

+ `PROBLEM` is an instance of `OPTIMIZATION-PROBLEM`.

+ `NAME` is optional and is suggested to be a symbol. `EQL` is used to
compare name instances. If not supplied, a symbol is generated.

+ `UB` is optional and must be a number describing the upper bound of
this variable or an infinity keyword. If not supplied it defaults to
positive infinity.

+ `LB` is optional and must be a number describing the lower bound of
this variable or an infinity keyword. If not supplied it defaults to
negative infinity.

The new variable instance is returned unless a variable already exists
with the same name, in which case `NIL` is returned."

  (let ((var (make-instance 'continuous-variable :name name :lower-bound lb :upper-bound ub)))
    (add-variable! problem var)))

(defun-deprecated
    (add-integer-variable! "Use (ADD-VARIABLE! PROBLEM (MAKE-INSTANCE 'INTEGER-VARIABLE)) instead.")
    (problem &key (name (gensym "INTEGER-VAR")) (ub :infinity) (lb :-infinity))
  "=> new `CONTINUOUS-VARIABLE` object or nil

Sugar for adding a constructing a new continuous variable and adding
it to an optimization problem.

+ `PROBLEM` is an instance of `OPTIMIZATION-PROBLEM`.

+ `NAME` is optional and is suggested to be a symbol. `EQL` is used to
compare name instances. If not supplied, a symbol is generated.

+ `UB` is optional and must be a number describing the upper bound of
this variable or an infinity keyword. If not supplied it defaults to
positive infinity.

+ `LB` is optional and must be a number describing the lower bound of
this variable or an infinity keyword. If not supplied it defaults to
negative infinity.

The new variable instance is returned unless a variable already exists
with the same name, in which case `NIL` is returned."

  (let ((var (make-instance 'integer-variable :name name :lower-bound lb :upper-bound ub)))
    (add-variable! problem var)))
