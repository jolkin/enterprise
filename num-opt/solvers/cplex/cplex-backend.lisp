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

(uiop:define-package #:num-opt/solvers/cplex
    (:use #:cl
          #:num-opt/solvers/base
          #:cplex-cffi
          #:num-opt/models
          #:num-opt/expressions)
  (:local-nicknames (#:float #:float-features)
                    (#:bind #:claw-cplex))
  (:shadowing-import-from #:num-opt/models
                          #:expression)
  (:shadow #:+infinity+)
  (:export #:cplex-solver
           #:get-conflicts))

(in-package :num-opt/solvers/cplex)

;; Define the ipopt class
(defclass cplex-solver (numeric-solver)
  ((cplex-environment
    :accessor cplex-environment
    :documentation "The CPLEX environment for this solver.")
   (cplex-problem
    :accessor cplex-problem
    :documentation "The CPLEX problem.")
   (milp?
    :accessor milp?
    :initform nil
    :documentation "T iff the problem contains integer variables. Affects which
method is called to solve the problem.")
   (qp?
    :accessor qp?
    :initform nil
    :documentation "T iff the problem has a quadratic coefficient. Affects which
method is called to solve the problem.")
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

(defmethod solver-available-p ((name (eql 'cplex-solver)))
  (bind:cplex-loaded-and-linked-p))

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

(defmethod initialize-instance :after ((solver cplex-solver) &rest initargs)
  (let* ((env (open-cplex))
         (prob (create-cplex-problem env)))
    ;; First open a CPLEX environment for this problem.
    (setf (cplex-environment solver) env)
    ;; Next, set up finalizers so that these references in foreign memory are
    ;; released when this solver is garbage collected.
    (tg:finalize solver #'(lambda ()
                            (close-cplex env))))
  nil)

(defun initialize-problem (solver)
  "Clears any existing problem and reinserts the problem. Also cancels any
existing finalizations and installs a new one that destroys the correct
problem."
  (declare (type cplex-solver solver))
  (let* ((env (cplex-environment solver))
         (prob (create-cplex-problem env)))
    ;; First, destroy the existing problem, if any.
    (when (slot-boundp solver 'cplex-problem)
      (free-cplex-problem (cplex-environment solver) (cplex-problem solver)))
    ;; Then set the slot to the newest problem.
    (setf (cplex-problem solver) prob)
    ;; Clear existing finalization and install a new one.
    (tg:cancel-finalization solver)
    (tg:finalize solver #'(lambda ()
                            (free-cplex-problem env prob)
                            (close-cplex env)))
    ;; Last, install the problem into CPLEX.
    (do-variables (var (problem solver))
      (add-variable-cplex solver var))
    (do-constraints (c (problem solver))
      (add-constraint-cplex solver c))
    ;; When there is an objective function, add it.
    (when (objective (problem solver))
      (add-objective-cplex solver (objective (problem solver)))))
  (values))

(defmethod add-objective-cplex (solver (obj linear-objective))
  ;; First, assemble a list of
  (let ((indices nil)
        (values nil))
    (do-variables (var (problem solver))
      (let ((coeff (linear-coefficient obj var)))
        (unless (zerop coeff)
          (push (get-column-index-by-name (cplex-environment solver) (cplex-problem solver)
                                          (string (name var)))
                indices)
          (push (coerce coeff 'double-float) values))))
    (change-objective (cplex-environment solver) (cplex-problem solver) indices values)
    (change-objective-sense (cplex-environment solver) (cplex-problem solver) (maximize? obj))))

(defmethod add-objective-cplex (solver (obj quadratic-objective))
  (let ((i nil)
        (j nil)
        (values nil))
    ;; Retrieve indices and coefficients from quad constraint
    ;; Assemble list of row indices(i), column indices(j) and coefficients (values)
    (maphash #'(lambda (var12 var12-coeff)
                 (let ((var1 (car var12))
                       (var2 (cdr var12)))
                   (push (get-column-index-by-name (cplex-environment solver)
                                                   (cplex-problem solver)
                                                   (string (name var1)))
                         i)
                   (push (get-column-index-by-name (cplex-environment solver)
                                                   (cplex-problem solver)
                                                   (string (name var2)))
                         j)
                   (push (coerce var12-coeff 'double-float)
                         values)))
             (quadratic-coefficient-map obj))
    (loop :for var1 :in i
       :for var2 :in j
       :for value :in values
       :do
       (change-qp-coefficient (cplex-environment solver) (cplex-problem solver) var1 var2
                              ;; CPLEX sticks a 1/2 on the matrix for us
                              ;; automatically (how nice...). This means that
                              ;; we have to double any coefficients on the
                              ;; diagonal.
                              (if (eql var1 var2)
                                  (* 2 value)
                                  value)))
    (setf (qp? solver) t)
    (call-next-method)))

(defmethod add-variable-cplex (solver (var continuous-variable))
  ;; add the variable.
  (new-column (cplex-environment solver) (cplex-problem solver)
              0.0d0
              (if (or (eql (lower-bound var) float:double-float-negative-infinity)
                      (eql (lower-bound var) :-infinity))
                  (- cplex-cffi:+infinity+)
                  (coerce (lower-bound var) 'double-float))
              (if (or (eql (upper-bound var) float:double-float-positive-infinity)
                      (eql (upper-bound var) :infinity))
                  cplex-cffi:+infinity+
                  (coerce (upper-bound var) 'double-float))
              :name (string (name var)))
  (setf (variable->col solver var)
        (get-column-index-by-name (cplex-environment solver)
                                  (cplex-problem solver)
                                  (string (name var))))
  (values))

(defmethod add-variable-cplex (solver (var binary-variable))
  ;; add the variable.
  (new-column (cplex-environment solver) (cplex-problem solver)
              0.0d0
              0.0d0
              1.0d0
              :name (string (name var)) :variable-type :binary)
  (setf (milp? solver) t)
  (setf (variable->col solver var)
        (get-column-index-by-name (cplex-environment solver)
                                  (cplex-problem solver)
                                  (string (name var))))
  (values))

(defmethod add-variable-cplex (solver (var integer-variable))
  ;; add the variable.
  (new-column (cplex-environment solver) (cplex-problem solver)
              0.0d0
              (if (or (eql (lower-bound var) float:double-float-negative-infinity)
                      (eql (lower-bound var) :-infinity))
                  (- cplex-cffi:+infinity+)
                  (coerce (lower-bound var) 'double-float))
              (if (or (eql (upper-bound var) float:double-float-positive-infinity)
                      (eql (upper-bound var) :infinity))
                  cplex-cffi:+infinity+
                  (coerce (upper-bound var) 'double-float))
              :name (string (name var)) :variable-type :integer)
  (setf (milp? solver) t)
  (setf (variable->col solver var)
        (get-column-index-by-name (cplex-environment solver)
                                  (cplex-problem solver)
                                  (string (name var))))
  (values))

(defmethod add-constraint-cplex (solver (c linear-constraint))
  ;; Add the constraint.
  (let (idx)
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
      (new-row (cplex-environment solver) (cplex-problem solver) rhs
               :sense sense :range (if (eql sense :range)
                                       (coerce (- (upper-bound c) (lower-bound c)) 'double-float)
                                       0.0d0)
               :name (string (name c)))
      ;; Find the index of the row we just added.
      ;;
      ;; TODO: make this more efficient by not looking up the row idx.
      (setf idx (get-row-index-by-name (cplex-environment solver) (cplex-problem solver) (string (name c))))
      (setf (constraint->row solver c) idx)
      (do-variables (var (problem solver))
        (unless (zerop (linear-coefficient c var))
          (change-coefficient (cplex-environment solver) (cplex-problem solver)
                              idx (get-column-index-by-name (cplex-environment solver) (cplex-problem solver)
                                                            (string (name var)))
                              (coerce (linear-coefficient c var) 'double-float)))))))

(defmethod add-constraint-cplex (solver (c quadratic-constraint))
  ;; Add the constraint.
  (let ((idx)
        (linds '())
        (lcoeffs '())
        (qrows '())
        (qcols '())
        (qcoeffs '()))
    ;; Detect rhs and sense of constraint
    (multiple-value-bind (rhs sense) (cond
                                       ((or (eql (lower-bound c) :-infinity)
                                            (eql (lower-bound c) float:double-float-negative-infinity))
                                        (values (coerce (upper-bound c) 'double-float) :<=))
                                       ((or (eql (upper-bound c) :infinity)
                                            (eql (upper-bound c) float:double-float-positive-infinity))
                                        (values (coerce (lower-bound c) 'double-float) :>=))
                                       (t
                                        (error "Quadratic constraint has to be less-or-equal or greater-or-equal.")))

      ;; Retrieve indices and coefficients for linear part
      (maphash #'(lambda (var var-coeff)
                   (push (variable->col solver var)
                         linds)
                   (push (coerce var-coeff 'double-float)
                         lcoeffs))
               (linear-coefficient-map c))

      ;; Retrieve indices and coefficients for quadratic part
      (maphash #'(lambda (var12 var12-coeff)
                   (let ((var1 (car var12))
                         (var2 (cdr var12)))
                     (push (variable->col solver var1)
                           qrows)
                     (push (variable->col solver var2)
                           qcols)
                     (push (coerce var12-coeff 'double-float)
                           qcoeffs)))
                   (quadratic-coefficient-map c))

      ;; Add constraint
      (new-qconstr (cplex-environment solver)
                   (cplex-problem solver)
                   linds lcoeffs
                   qrows qcols qcoeffs
                   rhs
                   :sense sense
                   :name (string (name c)))


      ;; Find the index of the row we just added.
      ;; (setf idx (get-row-index-by-name (cplex-environment solver) (cplex-problem solver) (string (name c))))
      ;; (setf (constraint->row solver c) idx)

      ;; Set QP mode -- is this necessary if quad constraints and linear obj?
      (setf (qp? solver) t))))

(defmethod add-constraint-cplex (solver (c indicator-constraint))
  ;; Add the constraint.
  (let ((idx)
        (linds '())
        (lcoeffs '()))
    ;; Detect rhs and sense of constraint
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
                                        (error "Indicator constraints cannot have a range.")))

      ;; Retrieve indices and coefficients for linear part
      (maphash #'(lambda (var var-coeff)
                   (push (variable->col solver var)
                         linds)
                   (push (coerce var-coeff 'double-float)
                         lcoeffs))
               (linear-coefficient-map c))

      ;; Add constraint
      (new-indicator-constraint (cplex-environment solver)
                                (cplex-problem solver)
                                (variable->col solver (indicator-variable c))
                                (complemented c)
                                linds lcoeffs
                                rhs
                                :sense sense
                                :name (string (name c))))))

(defun solution-array-to-ht (solver x)
  (let ((result (make-hash-table)))
    (do-variables (var (problem solver) result)
      (setf (gethash var result)
            (aref x (get-column-index-by-name (cplex-environment solver)
                                              (cplex-problem solver)
                                              (string (name var))))))))

(defmethod solve ((solver cplex-solver) &key &allow-other-keys)
  (initialize-problem solver)
  ;; Call LPOpt
  (let (status
        x
        generic-status)
    (if (milp? solver)
        (mipopt (cplex-environment solver) (cplex-problem solver))
        (if (qp? solver)
            (qpopt (cplex-environment solver) (cplex-problem solver))
            (lpopt (cplex-environment solver) (cplex-problem solver))))
    (setf status (get-status (cplex-environment solver) (cplex-problem solver)))
    (setf generic-status (map-cplex-status-to-generic-status status))
    (when (or (eql generic-status +status-optimal+)
              (eql generic-status +status-numeric-best+))
        (setf x (get-x (cplex-environment solver) (cplex-problem solver)))
        (setf (slot-value solver 'solution) (make-instance 'standard-solution
                                                           :problem (problem solver)
                                                           :objective-value (get-obj-val (cplex-environment solver) (cplex-problem solver))
                                                           :assignment-ht (solution-array-to-ht solver x)
                                                           :status-code status)))
    (values generic-status status)))

(defun map-cplex-status-to-generic-status (status)
  (case status
    ((:optimal :mip-optimal)
     +status-optimal+)
    ((:numeric-best :mip-optimal-tolerance)
     +status-numeric-best+)
    ((:infeasible :mip-infeasible)
     +status-infeasible+)
    (:unbounded
     +status-unbounded+)
    (t
     +status-other-failure+)))

(defmethod get-conflicts ((solver cplex-solver) &key &allow-other-keys)
  (multiple-value-bind (status rows cols)
      (get-and-refine-conflicts (cplex-environment solver) (cplex-problem solver))
    (values
     status
     (mapcar #'(lambda (x) (cons (row->constraint solver (car x)) (cdr x))) rows)
     (mapcar #'(lambda (x) (cons (col->variable solver (car x)) (cdr x))) cols))))

(defmethod write-to-file ((solver cplex-solver) filename &key &allow-other-keys)
  (write-prob (cplex-environment solver) (cplex-problem solver) filename))

;; (defun map-ipopt-status-to-generic-status (status)
;;   (case status
;;  (:solve-succeeded
;;   *status-optimal*)
;;  (:solved-to-acceptable-level
;;   *status-numeric-best*)
;;  (:infeasible-problem-detected
;;   *status-infeasible*)
;;  ((:search-direction-becomes-too-small
;;    :diverging-iterates :user-requested-stop
;;    :restoration-failed :error-in-step-computation
;;    :not-enough-degrees-of-freedom
;;    :invalid-problem-definition
;;    :invalid-option
;;    :invalid-number-detected
;;    :unrecoverable-exception
;;    :nonipopt-exception-thrown
;;    :insufficient-memory :internal-error)
;;   *status-other-failure*)
;;  (t
;;   *status-other*)))

;; (defun solution-array-to-ht (var-map solution)
;;   "=> hash table mapping variable instances to their value in the
;; solution."
;;   (let ((solution-map (make-hash-table :test #'eq :size (hash-table-count var-map))))
;;  (flet ((record-solution (k v)
;;           (setf (gethash k solution-map) (aref solution v))))
;;    (maphash #'record-solution var-map))
;;  solution-map))

;; (defun make-variable-structures (problem)
;;   "=> (values var-map lb ub)

;; Given a problem, returns a map that goes from variable instances to
;; row numbers, and arrays for the lower and upper bounds of each
;; variable."
;;   (let* ((number-of-variables (length (variables problem)))
;;       (var-map (make-hash-table :test #'eq
;;                                 :size number-of-variables))
;;       (lb (make-array number-of-variables :element-type 'double-float))
;;       (ub (make-array number-of-variables :element-type 'double-float))
;;       (j 0))
;;  (dolist (var (variables problem) (values var-map lb ub))
;;    ;; Set the row number of this variable.
;;    (setf (gethash var var-map) j)
;;    ;; Set the lower-bound.
;;    (setf (aref lb j) (if (eql *-infty* (lower-bound var))
;;                         +negative-infinity+
;;                         (coerce (lower-bound var) 'double-float)))
;;    ;; Set the upper-bound.
;;    (setf (aref ub j) (if (eql *infty* (upper-bound var))
;;                         +positive-infinity+
;;                         (coerce (upper-bound var) 'double-float)))
;;    ;; increment the counter.
;;    (incf j))))

;; (defun make-constraint-structures (problem)
;;   "=> (values constraint-map lb ub)

;; Given a problem, returns a map that goes from constraint instances to
;; column numbers, and arrays for the lower and upper bounds of each
;; constraint."
;;   (let* ((number-of-constraints (length (constraints problem)))
;;       (constraint-map (make-hash-table :test #'eq
;;                                        :size number-of-constraints))
;;       (lb (make-array number-of-constraints :element-type 'double-float))
;;       (ub (make-array number-of-constraints :element-type 'double-float))
;;       (j 0))
;;  (dolist (c (constraints problem) (values constraint-map lb ub))
;;    ;; Set the column number of this constraint.
;;    (setf (gethash c constraint-map) j)
;;    ;; Set the lower-bound.
;;    (setf (aref lb j) (if (eql *-infty* (lower-bound c))
;;                         +negative-infinity+
;;                         (coerce (lower-bound c) 'double-float)))
;;    ;; Set the upper-bound.
;;    (setf (aref ub j) (if (eql *infty* (upper-bound c))
;;                         +positive-infinity+
;;                         (coerce (upper-bound c) 'double-float)))
;;    ;; increment the counter.
;;    (incf j))))

;; ;;; convert an array to a variable-grounding.
;; (defun array-to-grounding (var-map x)
;;   (let ((ht (make-hash-table :test #'eq
;;                           :size (hash-table-count var-map))))
;;  (flet ((record-assignment (k v)
;;           (setf (gethash k ht) (array-ref x v))))
;;    (maphash #'record-assignment var-map))
;;  (make-hash-table-grounding ht)))

;; ;;; convert a variable-grounding to an array.
;; (defun grounding-to-array (var-map var-grounding)
;;   (let ((output-array (make-array (hash-table-count var-map)
;;                                :element-type 'double-float)))
;;  (flet ((insert-in-array (k v)
;;           ;; k is the variable instance
;;           ;; v is the array index
;;           (setf (aref output-array v)
;;                 (coerce (value-of-variable k var-grounding) 'double-float))))
;;    (maphash #'insert-in-array var-map))
;;  output-array))

;; ;;; These are the real callbacks.

;; (defun evaluate-objective (solver n x new-x?)
;;   (declare (ignore n new-x?))
;;   (with-slots (problem var-map) solver
;;  (let ((grounding (array-to-grounding var-map x)))
;;    (values t
;;            (coerce (evaluate (expression (objective problem)) grounding) 'double-float)))))

;; (defun evaluate-objective-gradient (solver n x new-x? gradient)
;;   (declare (ignore n new-x?))
;;   (with-slots (problem var-map) solver
;;  (let ((grounding (array-to-grounding var-map x)))
;;    (flet ((eval-gradient (variable idx)
;;             (setf (array-ref gradient idx)
;;                   (coerce (evaluated (expression (objective problem)) variable grounding)
;;                           'double-float))))
;;      (maphash #'eval-gradient var-map))))
;;   t)

;; (defun evaluate-constraints (solver n x new-x? m constraints)
;;   (declare (ignore n m new-x?))
;;   (with-slots (problem constraint-map var-map) solver
;;  (let ((grounding (array-to-grounding var-map x)))
;;    (flet ((eval-constraint (constraint idx)
;;             (setf (array-ref constraints idx)
;;                   (coerce (evaluate (expression constraint) grounding)
;;                           'double-float))))
;;      (maphash #'eval-constraint constraint-map))))
;;   t)

;; (defun evaluate-jacobian-structure (solver num-vars num-constraints number-of-elements i-row j-col)
;;   (declare (ignore solver number-of-elements))
;;   ;; for now, assume a jacobian that is dense.
;;   (let ((k 0))
;;  (dotimes (c num-constraints)
;;    (dotimes (var num-vars)
;;      (setf (array-ref i-row k) c)
;;      (setf (array-ref j-col k) var)
;;      (incf k))))
;;   t)

;; (defun evaluate-jacobian (solver n x new-x? m number-of-elements values)
;;   (declare (ignore m new-x? number-of-elements))
;;   (with-slots (problem constraint-map var-map) solver
;;  (let ((grounding (array-to-grounding var-map x)))
;;    (labels ((eval-gradient (constraint c-idx)
;;               ;; map over all variables, taking derivatives.
;;               (maphash #'(lambda (variable var-idx)
;;                            (setf (array-ref values (+ (* n c-idx) var-idx))
;;                                  (coerce (evaluated (expression constraint) variable grounding)
;;                                          'double-float)))
;;                        var-map)))
;;      (maphash #'eval-gradient constraint-map))))
;;   t)
