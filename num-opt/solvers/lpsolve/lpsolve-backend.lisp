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
;;;;   Peng Yu, Cheng Fang, Eric Timmons

(uiop:define-package #:num-opt/solvers/lpsolve
    (:use #:cl
          #:num-opt/solvers/base
          #:lpsolve-cffi
          #:num-opt/models
          #:num-opt/expressions)
  (:local-nicknames (#:float #:float-features))
  (:shadowing-import-from #:num-opt/models
                          #:expression)
  (:shadow #:+infinity+)
  (:export #:lpsolve-solver))

(in-package :num-opt/solvers/lpsolve)

;; Define the lpsolve class
(defclass lpsolve-solver (numeric-solver)
  ((lpsolve-problem
    :accessor lpsolve-problem
    :documentation "The LPSolve problem.")
   (constraint->row-map
    :accessor constraint->row-map
    :initform (make-hash-table)
    :documentation "Maps constraint objects to their row index.")
   (row->constraint-map
    :accessor row->constraint-map
    :initform (make-hash-table)
    :documentation "Maps row indices to constraint objects.")
   (variable->col-map
    :accessor variable->col-map
    :initform (make-hash-table)
    :documentation "Maps variable objects to their col index.")
   (col->variable-map
    :accessor col->variable-map
    :initform (make-hash-table)
    :documentation "Maps col indices to variable objects.")))

(defmethod solver-available-p ((name (eql 'lpsolve-solver)))
  t)

(defun constraint->row (solver constraint)
  (gethash constraint (constraint->row-map solver)))

(defun (setf constraint->row) (row solver constraint)
  (setf (gethash constraint (constraint->row-map solver)) row)
  (setf (gethash row (row->constraint-map solver)) constraint))

(defun row->constraint (solver row)
  (gethash row (row->constraint-map solver)))

(defun (setf row->constraint) (constraint solver row)
  (setf (gethash constraint (constraint->row-map solver)) row)
  (setf (gethash row (row->constraint-map solver)) constraint))

(defun variable->col (solver variable)
  (gethash variable (variable->col-map solver)))

(defun (setf variable->col) (col solver variable)
  (setf (gethash variable (variable->col-map solver)) col)
  (setf (gethash col (col->variable-map solver)) variable))

(defun col->variable (solver col)
  (gethash col (col->variable-map solver)))

(defun (setf col->variable) (variable solver col)
  (setf (gethash variable (variable->col-map solver)) col)
  (setf (gethash col (col->variable-map solver)) variable))

(defmethod initialize-instance :after ((solver lpsolve-solver) &rest initargs)

  (declare (ignore initargs))

  (let* ((prob (create-lpsolve-problem)))
    (setf (lpsolve-problem solver) prob)
    ;; Set up finalizers so that these references in foreign memory are
    ;; released when this solver is garbage collected.
    (tg:finalize solver #'(lambda ()
                            (free-lpsolve-problem prob))))
  nil)

(defun initialize-problem (solver)
  "Clears any existing problem and reinserts the problem. Also cancels any
existing finalizations and installs a new one that destroys the correct
problem."
  (declare (type lpsolve-solver solver))
  (let* ((prob (create-lpsolve-problem))
         (rows 0))
    ;; First, destroy the existing problem, if any.
    (when (slot-boundp solver 'lpsolve-problem)
      (free-lpsolve-problem (lpsolve-problem solver)))
    ;; Then set the slot to the newest problem.
    (setf (lpsolve-problem solver) prob)
    ;; Clear existing finalization and install a new one.
    (tg:cancel-finalization solver)
    (tg:finalize solver #'(lambda ()
                            (free-lpsolve-problem prob)))

    ;; preallocate memory
    (resize-lp (lpsolve-problem solver)
               (+ 1
                  (number-of-constraints (problem solver))
                  (number-of-constraints (problem solver)))
               (+ 1
                  (number-of-variables (problem solver))))

    ;; Last, install the problem into LPSOLVE.
    (do-variables (var (problem solver))
      (add-variable-lpsolve solver var))
    ;; When there is an objective function, add it.
    (when (objective (problem solver))
      (add-objective-lpsolve solver (objective (problem solver))))
    ;; turn on add row mode to increase loading speed
    (set-add-rowmode (lpsolve-problem solver) t)

    ;; add constraints
    (do-constraints (c (problem solver))
      (add-constraint-lpsolve solver c)
      (setf rows (+ 1 rows))
      (setf (constraint->row solver c) rows))

    ;; turn off add row mode when model constructed
    (set-add-rowmode (lpsolve-problem solver) nil))
  (values))

(defmethod add-objective-lpsolve (solver (obj linear-objective))
  ;; First, assemble a list of objective coefficients
  (let ((values (list 0d0)))
    (do-variables (var (problem solver))
      (let ((coeff (linear-coefficient obj var)))
        (nconc values (list (coerce coeff 'double-float)))))
    (set-objective (lpsolve-problem solver) values)
    (change-objective-sense (lpsolve-problem solver) (maximize? obj))))

(defmethod add-variable-lpsolve (solver (var continuous-variable))
  ;; add the variable.
  (new-column (lpsolve-problem solver)
              0.0d0
              (if (or (eql (lower-bound var) float:double-float-negative-infinity)
                      (eql (lower-bound var) :-infinity))
                  nil
                  (coerce (lower-bound var) 'double-float))
              (if (or (eql (upper-bound var) float:double-float-positive-infinity)
                      (eql (upper-bound var) :infinity))
                  nil
                  (coerce (upper-bound var) 'double-float))
              :name (string (name var)))
  (setf (variable->col solver var)
        (get-column-index-by-name (lpsolve-problem solver)
                                  (string (name var))))
  (values))

(defmethod add-variable-lpsolve (solver (var binary-variable))
  ;; add the variable.
  (new-column (lpsolve-problem solver)
              0.0d0
              0.0d0
              1.0d0
              :name (string (name var)) :variable-type :binary)
  (setf (variable->col solver var)
        (get-column-index-by-name (lpsolve-problem solver)
                                  (string (name var))))
  (values))

(defmethod add-variable-lpsolve (solver (var integer-variable))
  ;; add the variable.
  (new-column (lpsolve-problem solver)
              0.0d0
              (if (or (eql (lower-bound var) float:double-float-negative-infinity)
                      (eql (lower-bound var) :-infinity))
                  nil
                  (coerce (lower-bound var) 'double-float))
              (if (or (eql (upper-bound var) float:double-float-positive-infinity)
                      (eql (upper-bound var) :infinity))
                  nil
                  (coerce (upper-bound var) 'double-float))
              :name (string (name var)) :variable-type :integer)
  (setf (variable->col solver var)
        (get-column-index-by-name (lpsolve-problem solver)
                                  (string (name var))))
  (values))

(defmethod add-constraint-lpsolve (solver (c linear-constraint))
  ;; Add the constraint.
  (let ((constraint-values '())
        (var-idx '())
        indiv-time)
    (multiple-value-bind (rhs sense) (cond
                                       ((eql (lower-bound c) (upper-bound c))
                                        (values (coerce (lower-bound c) 'double-float) :=))
                                       ((or (eql (lower-bound c) :-infinity)
                                            (eql (lower-bound c) float:double-float-negative-infinity))
                                        (values (coerce (upper-bound c) 'double-float) :<=))
                                       ((or (eql (upper-bound c) :infinity)
                                            (eql (upper-bound c) float:double-float-positive-infinity))
                                        (values (coerce (lower-bound c) 'double-float) :>=))
                                       (t
                                        (values (coerce (lower-bound c) 'double-float) :range)))


      ;; find the index and values of the nonzero coefficients
      (let ((i 0))
        (do-variables (var (problem solver))
          (setf i (+ 1 i))
          (unless (zerop (linear-coefficient c var))
            (push (coerce (linear-coefficient c var) 'double-float) constraint-values)
            (push i var-idx))))

      (if (equal sense :range)
          (progn
            (new-row (lpsolve-problem solver)
                     constraint-values
                     var-idx
                     (coerce (upper-bound c) 'double-float)
                     :sense :<=
                     :name (string (format nil "~A-UB" (name c))))

            (new-row (lpsolve-problem solver)
                     constraint-values
                     var-idx
                     (coerce (lower-bound c) 'double-float)
                     :sense :>=
                     :name (string (format nil "~A-LB" (name c)))))
          (new-row (lpsolve-problem solver)
                   constraint-values
                   var-idx
                   rhs
                   :sense sense
                   :name (string (name c)))))))

(defun solution-array-to-ht (solver x)
  (let ((result (make-hash-table)))
    (do-variables (var (problem solver) result)
      (setf (gethash var result)
            (aref x (- (get-column-index-by-name (lpsolve-problem solver)
                                                 (string (name var))) 1))))))

(defmethod solve ((solver lpsolve-solver) &key &allow-other-keys)
  (initialize-problem solver)
  ;; Call LPSolve
  (let (status
        x
        generic-status)

    (setf status (solve-lpsolve-problem (lpsolve-problem solver)))
    (setf generic-status (map-lpsolve-status-to-generic-status status))
    (when (or (eql generic-status +status-optimal+)
              (eql generic-status +status-numeric-best+))
        (setf x (get-x (lpsolve-problem solver)))
        (setf (slot-value solver 'solution) (make-instance 'standard-solution
                                                           :problem (problem solver)
                                                           :objective-value (get-obj-val (lpsolve-problem solver))
                                                           :assignment-ht (solution-array-to-ht solver x)
                                                           :status-code status)))
    (values generic-status status)))

(defun map-lpsolve-status-to-generic-status (status)
  (case status
    ((:optimal)
     +status-optimal+)
    ((:sub-optial)
     +status-numeric-best+)
    (:infeasible
     +status-infeasible+)
    (:unbounded
     +status-unbounded+)
    (t
     +status-other-failure+)))


(defmethod write-to-file ((solver lpsolve-solver) filename &key &allow-other-keys)
  (write-prob (lpsolve-problem solver) filename))
