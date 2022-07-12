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

(uiop:define-package #:num-opt/solvers/ipopt
    (:use #:cl
          #:num-opt/solvers/base
          #:ipopt-cffi
          #:num-opt/models
          #:num-opt/expressions)
  (:local-nicknames (#:float #:float-features))
  (:shadowing-import-from #:num-opt/models
                          #:expression)
  (:export #:ipopt-solver))

(in-package :num-opt/solvers/ipopt)

;; Define the ipopt class
(defclass ipopt-solver (numeric-solver)
  ((ipopt-problem
    :reader ipopt-problem
    :documentation "The IPOPT problem structure from ipopt-cffi.")
   (var-map
    :accessor var-map
    :documentation "The current mapping from variables to column
numbers.")
   (constraint-map
    :accessor constraint-map
    :documentation "The current mapping from constraints to row
numbers.")))

(defmethod solver-available-p ((name (eql 'ipopt-solver)))
  t)

;;; IPOpt does not allow you to modify a problem once it has been
;;; entered. Therefore we will just re-enter the problem from scratch
;;; every time we call IPOpt on it. Some small tweaks can be made to
;;; this in the future (like caching bounds in foreign arrays), but
;;; this is sufficient for a first version.

(defmethod solve ((solver ipopt-solver) &key initial-point &allow-other-keys)
  ;; Make sure we're given an initial point.
  (assert initial-point (initial-point) "When using IPOPT as the
solver, an initial point must be given.")
  (assert (typep initial-point 'variable-grounding)
          (initial-point) "The initial-point must be of type
VARIABLE-GROUNDING.")
  ;; Construct the callback functions to be given to IPOPT.
  (flet ((objective-fn (n x new-x?)
           (evaluate-objective solver n x new-x?))
         (objective-gradient-fn (n x new-x? gradient)
           (evaluate-objective-gradient solver n x new-x? gradient))
         (constraint-fn (n x new-x? m constraints)
           (evaluate-constraints solver n x new-x? m constraints))
         (jacobian-structure-fn (n m number-of-elements i-row j-col)
           (evaluate-jacobian-structure solver n m number-of-elements i-row j-col))
         (jacobian-fn (n x new-x? m number-of-elements values)
           (evaluate-jacobian solver n x new-x? m number-of-elements values)))

    ;; Construct the ipopt problem
    (with-slots (ipopt-problem problem solution) solver
      ;; Gather the data needed for the problem to be constructed.
      (multiple-value-bind (var-map var-lb var-ub) (make-variable-structures problem)
        (setf (var-map solver) var-map)
        (multiple-value-bind (c-map c-lb c-ub) (make-constraint-structures problem)
          (setf (constraint-map solver) c-map)
          (let ((num-vars (hash-table-count var-map))
                (num-constraints (hash-table-count c-map)))
            ;; Now create the problem
            (setf ipopt-problem
                  (make-ipopt-problem num-vars var-lb var-ub
                                      num-constraints c-lb c-ub
                                      ;; For now, assume a dense
                                      ;; jacobian.
                                      (* num-vars num-constraints)
                                      #'objective-fn
                                      #'objective-gradient-fn
                                      #'constraint-fn
                                      #'jacobian-fn
                                      #'jacobian-structure-fn))))
        ;; Set direction of optimization.
        (set-objective-scaling ipopt-problem (if (maximize? (objective problem))
                                                 -1d0
                                                 1d0))
        ;; Now, nicely ask IPOPT to solve the problem for us :)
        (multiple-value-bind (x obj-val status)
            (solve-ipopt-problem ipopt-problem
                                 (grounding-to-array var-map initial-point))
          (setf solution (make-instance 'standard-solution
                                        :problem problem
                                        :objective-value obj-val
                                        :assignment-ht (solution-array-to-ht var-map x)
                                        :status-code status))
          ;; Now figure out what status we should return
          (values (map-ipopt-status-to-generic-status status)
                  status))))))

(defun map-ipopt-status-to-generic-status (status)
  (case status
    (:solve-succeeded
     +status-optimal+)
    (:solved-to-acceptable-level
     +status-numeric-best+)
    (:infeasible-problem-detected
     +status-infeasible+)
    ((:search-direction-becomes-too-small
      :diverging-iterates :user-requested-stop
      :restoration-failed :error-in-step-computation
      :not-enough-degrees-of-freedom
      :invalid-problem-definition
      :invalid-option
      :invalid-number-detected
      :unrecoverable-exception
      :nonipopt-exception-thrown
      :insufficient-memory :internal-error)
     +status-other-failure+)
    (t
     +status-other+)))

(defun solution-array-to-ht (var-map solution)
  "=> hash table mapping variable instances to their value in the
solution."
  (let ((solution-map (make-hash-table :test #'eq :size (hash-table-count var-map))))
    (flet ((record-solution (k v)
             (setf (gethash k solution-map) (aref solution v))))
      (maphash #'record-solution var-map))
    solution-map))

(defun make-variable-structures (problem)
  "=> (values var-map lb ub)

Given a problem, returns a map that goes from variable instances to
row numbers, and arrays for the lower and upper bounds of each
variable."
  (let* ((number-of-variables (number-of-variables problem))
         (var-map (make-hash-table :test #'eq
                                   :size number-of-variables))
         (lb (make-array number-of-variables :element-type 'double-float))
         (ub (make-array number-of-variables :element-type 'double-float))
         (j 0))
    (do-variables (var problem (values var-map lb ub))
      ;; Set the row number of this variable.
      (setf (gethash var var-map) j)
      ;; Set the lower-bound.
      (setf (aref lb j) (if (eql :-infinity (lower-bound var))
                           +negative-infinity+
                           (coerce (lower-bound var) 'double-float)))
      ;; Set the upper-bound.
      (setf (aref ub j) (if (eql :infinity (upper-bound var))
                           +positive-infinity+
                           (coerce (upper-bound var) 'double-float)))
      ;; increment the counter.
      (incf j))))

(defun make-constraint-structures (problem)
  "=> (values constraint-map lb ub)

Given a problem, returns a map that goes from constraint instances to
column numbers, and arrays for the lower and upper bounds of each
constraint."
  (let* ((number-of-constraints (number-of-constraints problem))
         (constraint-map (make-hash-table :test #'eq
                                          :size number-of-constraints))
         (lb (make-array number-of-constraints :element-type 'double-float))
         (ub (make-array number-of-constraints :element-type 'double-float))
         (j 0))
    (do-constraints (c problem (values constraint-map lb ub))
      ;; Set the column number of this constraint.
      (setf (gethash c constraint-map) j)
      ;; Set the lower-bound.
      (setf (aref lb j) (if (eql :-infinity (lower-bound c))
                           +negative-infinity+
                           (coerce (lower-bound c) 'double-float)))
      ;; Set the upper-bound.
      (setf (aref ub j) (if (eql :infinity (upper-bound c))
                           +positive-infinity+
                           (coerce (upper-bound c) 'double-float)))
      ;; increment the counter.
      (incf j))))

;;; convert an array to a variable-grounding.
(defun array-to-grounding (var-map x)
  (let ((ht (make-hash-table :test #'eq
                             :size (hash-table-count var-map))))
    (flet ((record-assignment (k v)
             (setf (gethash k ht) (array-ref x v))))
      (maphash #'record-assignment var-map))
    (make-hash-table-grounding ht)))

;;; convert a variable-grounding to an array.
(defun grounding-to-array (var-map var-grounding)
  (let ((output-array (make-array (hash-table-count var-map)
                                  :element-type 'double-float)))
    (flet ((insert-in-array (k v)
             ;; k is the variable instance
             ;; v is the array index
             (setf (aref output-array v)
                   (coerce (value-of-variable k var-grounding) 'double-float))))
      (maphash #'insert-in-array var-map))
    output-array))

;;; These are the real callbacks.

(defun evaluate-objective (solver n x new-x?)
  (declare (ignore n new-x?))
  (with-slots (problem var-map) solver
    (let ((grounding (array-to-grounding var-map x)))
      (values t
              (coerce (evaluate (expression (objective problem)) grounding) 'double-float)))))

(defun evaluate-objective-gradient (solver n x new-x? gradient)
  (declare (ignore n new-x?))
  (with-slots (problem var-map) solver
    (let ((grounding (array-to-grounding var-map x)))
      (flet ((eval-gradient (variable idx)
               (setf (array-ref gradient idx)
                     (coerce (evaluated (expression (objective problem)) variable grounding)
                             'double-float))))
        (maphash #'eval-gradient var-map))))
  t)

(defun evaluate-constraints (solver n x new-x? m constraints)
  (declare (ignore n m new-x?))
  (with-slots (problem constraint-map var-map) solver
    (let ((grounding (array-to-grounding var-map x)))
      (flet ((eval-constraint (constraint idx)
               (setf (array-ref constraints idx)
                     (coerce (evaluate (expression constraint) grounding)
                             'double-float))))
        (maphash #'eval-constraint constraint-map))))
  t)

(defun evaluate-jacobian-structure (solver num-vars num-constraints number-of-elements i-row j-col)
  (declare (ignore solver number-of-elements))
  ;; for now, assume a jacobian that is dense.
  (let ((k 0))
    (dotimes (c num-constraints)
      (dotimes (var num-vars)
        (setf (array-ref i-row k) c)
        (setf (array-ref j-col k) var)
        (incf k))))
  t)

(defun evaluate-jacobian (solver n x new-x? m number-of-elements values)
  (declare (ignore m new-x? number-of-elements))
  (with-slots (problem constraint-map var-map) solver
    (let ((grounding (array-to-grounding var-map x)))
      (labels ((eval-gradient (constraint c-idx)
                 ;; map over all variables, taking derivatives.
                 (maphash #'(lambda (variable var-idx)
                              (setf (array-ref values (+ (* n c-idx) var-idx))
                                    (coerce (evaluated (expression constraint) variable grounding)
                                            'double-float)))
                          var-map)))
        (maphash #'eval-gradient constraint-map))))
  t)

;; (eval-when (load)
;;   (register-solver :ipopt 'ipopt-solver 100))
