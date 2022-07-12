(uiop:define-package #:opsat-v3/subsolvers/ipopt/all
    (:use #:cl
          #:ipopt-cffi
          #:odo
          #:opsat-v3/state-space/vars/all
          #:opsat-v3/odo/problem-spec
          #:opsat-v3/odo/csp-view
          #:opsat-v3/utils/normal
          #:alexandria)
  (:shadow #:median)
  (:import-from #:opsat-v3/state-space/defs
                #:state-space/get-variable
                #:state-space/objective-goal
                #:state-space/odo-objective-function)
  (:export #:consistency-checker
           #:consistency-checker-with-optimizer))

(in-package #:opsat-v3/subsolvers/ipopt/all)

(defparameter *inequality-epsilon* 1d-8
  "Numerical solvers can't actually handle strict inequalities - they lead
to non-convex problems. We approximate by adding or subtracting a small
epsilon to the right hand side value.")

(define-constant +known-constraint-types+ '(odo:linear-eq-predicate linear-ne-predicate
                                            linear-gt-predicate linear-ge-predicate
                                            linear-lt-predicate linear-le-predicate
                                            normal-cdf-eq-predicate simple-temporal-predicate
                                            soft-simple-temporal-predicate) :test #'equal)

(define-constant +temporal-constraint-types+ '(odo:simple-temporal-predicate
                                               odo:soft-simple-temporal-predicate) :test #'equal)

(defun include-temporal-predicate-p (constraint)
  (let ((type (odo-predicate/type constraint)))
    (or (member type +temporal-constraint-types+ :test #'typep)
        (and (typep type 'half-reif-predicate)
             (or (member (odo-predicate/type (odo-predicate/antecedent constraint))
                         +temporal-constraint-types+ :test #'typep)
                 (member (odo-predicate/type (odo-predicate/consequent constraint))
                         +temporal-constraint-types+ :test #'typep)))
        (and (typep type 'full-reif-predicate)
             (or (member (odo-predicate/type (odo-predicate/left constraint))
                         +temporal-constraint-types+ :test #'typep)
                 (member (odo-predicate/type (odo-predicate/right constraint))
                         +temporal-constraint-types+ :test #'typep))))))

(defgeneric canonicalize-pred (pred-type pred)
  (:documentation "return canonicalized predicate for optimization."))

(defmethod canonicalize-pred ((pred-type half-reif-predicate) pred)
  (let ((left (odo-predicate/antecedent pred))
        (right (odo-predicate/consequent pred)))
    (if (member left +temporal-constraint-types+)
        (let ((canonicalized-lefts (canonicalize-pred (odo-predicate/type left) left)))
          (loop :for c :in canonicalized-lefts
             :collect (make-predicate 'half-reif
                                      :antecedent c
                                      :consequent right)))
        (let ((canonicalized-rights (canonicalize-pred (odo-predicate/type right) right)))
          (loop :for c :in canonicalized-rights
             :collect (make-predicate 'half-reif
                                      :antecedent left
                                      :consequent c))))))

(defmethod canonicalize-pred ((pred-type full-reif-predicate) pred)
  (let ((left (odo-predicate/antecedent pred))
        (right (odo-predicate/consequent pred)))
    (if (member left +temporal-constraint-types+)
        (let ((canonicalized-lefts (canonicalize-pred (odo-predicate/type left) left)))
          (loop :for c :in canonicalized-lefts
             :collect (make-predicate 'half-reif
                                      :antecedent c
                                      :consequent right)))
        (let ((canonicalized-rights (canonicalize-pred (odo-predicate/type right) right)))
          (loop :for c :in canonicalized-rights
             :collect (make-predicate 'half-reif
                                      :antecedent left
                                      :consequent c))))))

(defmethod canonicalize-pred ((pred-type simple-temporal-predicate) pred)
  (let ((to-event (odo-predicate/to-event pred))
        (from-event (odo-predicate/from-event pred))
        (lower-bound (odo-predicate/lower-bound pred))
        (upper-bound (odo-predicate/upper-bound pred))
        (out nil))
    (unless (eql lower-bound +-infinity+)
      (push (make-predicate 'linear-ge
                            :coeffs (list 1 -1)
                            :variables (list to-event from-event)
                            :value lower-bound)
            out))
    (unless (eql upper-bound +infinity+)
      (push (make-predicate 'linear-le
                            :coeffs (list 1 -1)
                            :variables (list to-event from-event)
                            :value upper-bound)
            out))
    out))

(defmethod canonicalize-pred ((pred-type soft-simple-temporal-predicate) pred)
  (let ((to-event (odo-predicate/to-event pred))
        (from-event (odo-predicate/from-event pred))
        (lower-bound (odo-predicate/lower-bound pred))
        (upper-bound (odo-predicate/upper-bound pred))
        (lb-slack (odo-predicate/lower-bound-slack-var pred))
        (ub-slack (odo-predicate/upper-bound-slack-var pred))
        (out nil))
    (unless (eql lower-bound +-infinity+)
      (if lb-slack
          (push (make-predicate 'linear-ge
                                :coeffs (list 1 1 -1)
                                :variables (list lb-slack to-event from-event)
                                :value lower-bound)
                out)
          (push (make-predicate 'linear-ge
                                :coeffs (list 1 -1)
                                :variables (list to-event from-event)
                                :value lower-bound)
                out)))
    (unless (eql upper-bound +infinity+)
      (if ub-slack
          (push (make-predicate 'linear-le
                                :coeffs (list 1 -1 -1)
                                :variables (list to-event from-event ub-slack)
                                :value upper-bound)
                out)
          (push (make-predicate 'linear-le
                                :coeffs (list 1 -1)
                                :variables (list to-event from-event)
                                :value upper-bound)
                out)))
    out))

(defun ipopt-can-handle-p (constraint)
  (let ((type (odo-predicate/type constraint)))
    (and (or (member type +known-constraint-types+ :test #'typep)
             (and (typep type 'half-reif-predicate)
                  (or (member (odo-predicate/type (odo-predicate/antecedent constraint))
                              +known-constraint-types+ :test #'typep)
                      (member (odo-predicate/type (odo-predicate/consequent constraint))
                              +known-constraint-types+ :test #'typep)))
             (and (typep type 'full-reif-predicate)
                  (or (member (odo-predicate/type (odo-predicate/left constraint))
                              +known-constraint-types+ :test #'typep)
                      (member (odo-predicate/type (odo-predicate/right constraint))
                              +known-constraint-types+ :test #'typep))))
         (notevery #'odo:assigned-p (odo-predicate/scope constraint)))))

(defun consistency-checker (state-space)
  (let* ((csp (make-csp-view-from-state state-space :default-view-type :canonical))
         ;; make a csp view so that we can get at the raw constraints.
         (constraints (get-raw-constraints csp)))
    (if constraints
        (when (solve-ipopt-prob-with-constraints constraints)
          (values t state-space))
        (values t state-space))))

(defun consistency-checker-with-optimizer (state-space)
  (let* ((csp (make-csp-view-from-state state-space :default-view-type :canonical))
         ;; make a csp view so that we can get at the raw constraints.
         (constraints (get-raw-constraints csp))
         vars
         (spec (csp-view/problem-spec csp))
         (var-map (problem-spec/var-map spec))
         (objective-function (state-space/odo-objective-function state-space))
         (objective-goal (state-space/objective-goal state-space))
         (get-ss-variable-from-csp-impl
          #'(lambda (v)
              (state-space/get-variable state-space
                                        (gethash (odo:name v) var-map)))))
    ;; get the continuous variables in the objective function.
    (setf vars
          (loop :for v :in (get-variables-from-objective-expression state-space var-map)
             :unless (odo:discrete-domain-p v)
             :collect (funcall get-ss-variable-from-csp-impl v)))
    (if (or constraints vars)
        (when (solve-ipopt-prob-with-constraints constraints vars objective-goal objective-function)
          (values t state-space))
        (values t state-space))))

(defun get-variables-from-objective-expression (ss var-map)
  (let ((objective-fun (state-space/odo-objective-function ss)))
    ;; TODO: partially implemented
    (flet ((get-ss-variable-from-csp-impl (v)
             (state-space/get-variable ss (gethash v var-map))))
      (cond
        ((odo:expression-p objective-fun)
         (odo:scope objective-fun
                               :variable-lookup-fun #'get-ss-variable-from-csp-impl))
        ((functionp objective-fun)
         (error "get-variables-from-objective-expression is not implemented ~
                 for objective functions of type FUNCTION."))
        ((odo:attribute-objective-function-p objective-fun)
         (mapcar #'car (odo:attribute-values-alist objective-fun)))
        (t
         (error "get-variables-from-objective-expression can't handle this objective function"))))))

(defun get-raw-constraints (csp)
  (let ((constraints nil))
    (loop :with it := (odo:constraint-iterator csp)
       :until (odo:it-done it)
       :for c := (odo:it-next it)
       :when (ipopt-can-handle-p c)
       :do (if (include-temporal-predicate-p c)
               (setf constraints (append constraints (canonicalize-pred (odo-predicate/type c) c)))
               (push c constraints)))
    constraints))

(defun simplify-linear (c)
  "Account for assigned variables."
  (let ((value (odo-predicate/value c))
        vars
        coeffs)
    (loop :for var :across (odo-predicate/variables c)
       :for coeff :across (odo-predicate/coeffs c)
       :when (odo:assigned-p var)
       :do (decf value (* coeff (odo:assigned-value var)))
       :else
       :do (push var vars)
       (push coeff coeffs))
    (values coeffs vars value)))

(defun vars-to-indices (vars var-ht)
  (loop :for v :in vars
     :collecting (gethash v var-ht)))

(defun make-linear-jacobian-snippet (coeffs)
  (loop :for coeff :in coeffs
     :collect `(setf (array-ref values (incf idx)) ,(coerce coeff 'double-float))))

(defun make-linear-eval-snippet (constraint-id coeffs vars var-ht)
  `((setf (array-ref constraint ,constraint-id)
          (+ ,@(loop :for coeff :in coeffs
                  :for var :in vars
                  :for var-id := (gethash var var-ht)
                  :collect `(* (array-ref x ,var-id) ,coeff))))))

(defgeneric process-constraint (type c id var-ht starting-point &optional negate-p))

(defmethod process-constraint ((type linear-eq-predicate) c id var-ht starting-point
                               &optional negate-p)
  (multiple-value-bind (coeffs vars value)
      (simplify-linear c)
    (when negate-p
      (error "can't handle /= constraints in ipopt"))
    (values (coerce value 'double-float)
            (coerce value 'double-float)
            (length vars)
            (vars-to-indices vars var-ht)
            (make-linear-jacobian-snippet coeffs)
            (make-linear-eval-snippet id coeffs vars var-ht))))

(defmethod process-constraint ((type linear-ge-predicate) c id var-ht starting-point
                               &optional negate-p)
  (multiple-value-bind (coeffs vars value)
      (simplify-linear c)
    (values (if negate-p
                +negative-infinity+
                (coerce value 'double-float))
            (if negate-p
                (- value *inequality-epsilon*)
                +positive-infinity+)
            (length vars)
            (vars-to-indices vars var-ht)
            (make-linear-jacobian-snippet coeffs)
            (make-linear-eval-snippet id coeffs vars var-ht))))

(defmethod process-constraint ((type linear-gt-predicate) c id var-ht starting-point
                               &optional negate-p)
  (multiple-value-bind (coeffs vars value)
      (simplify-linear c)
    (values (if negate-p
                +negative-infinity+
                (+ value *inequality-epsilon*))
            (if negate-p
                (coerce value 'double-float)
                +positive-infinity+)
            (length vars)
            (vars-to-indices vars var-ht)
            (make-linear-jacobian-snippet coeffs)
            (make-linear-eval-snippet id coeffs vars var-ht))))

(defmethod process-constraint ((type linear-le-predicate) c id var-ht starting-point
                               &optional negate-p)
  (multiple-value-bind (coeffs vars value)
      (simplify-linear c)
    (values (if negate-p
                (+ value *inequality-epsilon*)
                +negative-infinity+)
            (if negate-p
                +positive-infinity+
                (coerce value 'double-float))
            (length vars)
            (vars-to-indices vars var-ht)
            (make-linear-jacobian-snippet coeffs)
            (make-linear-eval-snippet id coeffs vars var-ht))))

(defmethod process-constraint ((type linear-lt-predicate) c id var-ht starting-point
                               &optional negate-p)
  (multiple-value-bind (coeffs vars value)
      (simplify-linear c)
    (values (if negate-p
                (coerce value 'double-float)
                +negative-infinity+)
            (if negate-p
                +positive-infinity+
                (- value *inequality-epsilon*))
            (length vars)
            (vars-to-indices vars var-ht)
            (make-linear-jacobian-snippet coeffs)
            (make-linear-eval-snippet id coeffs vars var-ht))))

(defmethod process-constraint ((type normal-cdf-eq-predicate) c id var-ht starting-point
                               &optional negate-p)
  (when negate-p
    (error "can't handle gaussian /= in ipopt"))
  (let ((rhs (odo-predicate/right c))
        (x (odo-predicate/variable c))
        (mu (odo-predicate/mu c))
        (sigma (odo-predicate/sigma c))
        (num-unassigned 0)
        (unassigned-vars nil)
        (jacobian-snippet nil)
        (eval-snippet (list `(setf (array-ref constraint ,id) 0.0d0))))
    (if (odo:assigned-p x)
        (push `(incf (array-ref constraint ,id)
                     ,(gaussian-cdf (coerce (odo:assigned-value x) 'double-float)
                                    mu sigma))
              eval-snippet)
        (progn
          (incf num-unassigned)
          (push x unassigned-vars)
          (push `(setf (array-ref values (incf idx))
                       (* (/ 1
                             (* ,sigma (sqrt (* 2 pi))))
                          (exp (- (/ (expt (- (array-ref x ,(gethash x var-ht)) ,mu) 2)
                                     (* 2 ,sigma ,sigma))))))
                jacobian-snippet)
          (push `(incf (array-ref constraint ,id)
                       (gaussian-cdf (array-ref x ,(gethash x var-ht))
                                     ,mu ,sigma))
                eval-snippet)
          (setf (aref starting-point (gethash x var-ht)) (coerce mu 'double-float))))
    (if (odo:assigned-p rhs)
        (push `(decf (array-ref constraint ,id) ,(odo:assigned-value rhs))
              eval-snippet)
        (progn
          (incf num-unassigned)
          (push rhs unassigned-vars)
          (push `(setf (array-ref values (incf idx)) -1d0) jacobian-snippet)
          (push `(decf (array-ref constraint ,id) (array-ref x ,(gethash rhs var-ht)))
                eval-snippet)
          (setf (aref starting-point (gethash rhs var-ht)) 0.5d0)))

    (nreversef unassigned-vars)
    (nreversef jacobian-snippet)
    (nreversef eval-snippet)

    (values (- 0d0 *inequality-epsilon*)
            (+ 0d0 *inequality-epsilon*)
            num-unassigned
            (vars-to-indices unassigned-vars var-ht)
            jacobian-snippet
            eval-snippet)))

(defmethod process-constraint ((type half-reif-predicate) c id var-ht starting-point
                               &optional negate-p)
  (declare (ignore negate-p))
  (let ((left (odo-predicate/antecedent c))
        (right (odo-predicate/consequent c)))
    (cond
      ((boolean-predicate-p left)
       (when (odo:assigned-value (odo-predicate/variable left))
         ;; antecedent is true, consequent must be as well.
         (process-constraint (odo-predicate/type right) right id var-ht starting-point)))
      ((boolean-predicate-p right)
       (unless (odo:assigned-value (odo-predicate/variable right))
         ;; consequent is false, antecedent must be as well.
         (process-constraint (odo-predicate/type left) left id var-ht starting-point t)))
      (t
       (error "Why are both sides not booleans??")))))

(defmethod process-constraint ((type full-reif-predicate) c id var-ht starting-point
                               &optional negate-p)
  (declare (ignore negate-p))
  (let ((left (odo-predicate/left c))
        (right (odo-predicate/right c)))
    (cond
      ((boolean-predicate-p left)
       (if (odo:assigned-value (odo-predicate/variable left))
           ;; left is true, right must be as well.
           (process-constraint (odo-predicate/type right) right id var-ht starting-point)
           ;; left is false, right must be as well.
           (process-constraint (odo-predicate/type right) right id var-ht starting-point t)))
      ((boolean-predicate-p right)
       (if (odo:assigned-value (odo-predicate/variable left))
           ;; right is true, left must be as well.
           (process-constraint (odo-predicate/type left) left id var-ht starting-point)
           ;; right is false, left must be as well.
           (process-constraint (odo-predicate/type left) left id var-ht starting-point t)))
      (t
       (error "Why are both sides not booleans??")))))

(defun make-jacobian-structure-fun (vars-by-constraints)
  (lambda (n m number-of-elements i-row j-col)
    (declare (ignore n m number-of-elements))
    (let ((idx -1)
          (constraint-id 0))
      (dolist (c vars-by-constraints)
        (dolist (var-id c)
          (setf (array-ref i-row (incf idx)) constraint-id)
          (setf (array-ref j-col idx) var-id))
        (incf constraint-id)))
    t))

(defun make-jacobian-fun (snippets)
  (compile nil `(lambda (n x new-x-p m number-of-elements values)
                  (declare (ignore n new-x-p m number-of-elements))
                  (declare (ignorable x values))
                  (let ((idx -1))
                    (declare (ignorable idx))
                    ,@(mapcan #'identity snippets))
                  t)))

(defun make-constraint-fun (snippets)
  (compile nil `(lambda (n x new-x-p m constraint)
                  (declare (ignore n new-x-p m))
                  (declare (ignorable constraint x))
                  ,@(mapcan #'identity snippets)
                  t)))

(defun odo-expression-to-form (expr var-name-ht var-array-name)
  (if (numberp expr)
      expr
      (%odo-expression-to-form (expression-type expr) expr var-name-ht var-array-name)))

(defgeneric %odo-expression-to-form (type expr var-name-ht var-array-name))

(defmethod %odo-expression-to-form ((type function-expression)
                                    expr var-name-ht var-array-name)
  (list* (expression/operator expr)
         (mapcar (rcurry #'odo-expression-to-form var-name-ht var-array-name)
                 (expression/operands expr))))

(defmethod %odo-expression-to-form ((type variable-reference-expression)
                                    expr var-name-ht var-array-name)
  `(array-ref ,var-array-name ,(gethash (expression/variable-name expr) var-name-ht)))

(defmethod %odo-expression-to-form ((type variable-expression)
                                    expr var-name-ht var-array-name)
  `(array-ref ,var-array-name ,(gethash (odo:name expr) var-name-ht)))

(defun make-objective-function (objective-goal objective-fun var-name-ht)
  (cond
    ((odo:expression-p objective-fun)
     (compile nil
              `(lambda (n x new-x-p)
                 (declare (ignore new-x-p n))
                 (declare (ignorable x))
                 (values t
                         (coerce
                          ,(if (eql objective-goal :minimize)
                               (odo-expression-to-form objective-fun var-name-ht 'x)
                               `(- ,(odo-expression-to-form objective-fun var-name-ht 'x)))
                          'double-float)))))
    ((functionp objective-fun)
     (error "make-objective-function is not implemented for objective functions of type FUNCTION."))
    ((odo:attribute-objective-function-p objective-fun)
     (error "make-objective-function is not implemented for objective functions of type FUNCTION."))
    (t
     (error "make-objective-function can't handle this objective function"))))

(defun make-objective-gradient (objective-goal objective-fun var-name-ht)
  (cond
    ((odo:expression-p objective-fun)
     (compile nil
              `(lambda (n x new-x-p gradient)
                 (declare (ignore n new-x-p))
                 (declare (ignorable x))
                 ,@(let ((out nil))
                     (maphash (lambda (var-name idx)
                                (push `(setf (array-ref gradient ,idx)
                                             (coerce
                                              ,(if (eql objective-goal :minimize)
                                                   (odo-expression-to-form
                                                    (gradient-expression objective-fun var-name)
                                                    var-name-ht 'x)
                                                   `(- ,(odo-expression-to-form
                                                         (gradient-expression objective-fun var-name)
                                                         var-name-ht 'x)))
                                              'double-float))
                                      out))
                              var-name-ht)
                     out))))
    ((functionp objective-fun)
     (error "make-objective-gradient is not implemented for objective functions of type FUNCTION."))
    ((odo:attribute-objective-function-p objective-fun)
     (error "make-objective-gradient is not implemented for objective functions of type FUNCTION."))
    (t
     (error "make-objective-gradient can't handle this objective function"))))

(defun default-objective-gradient (n x new-x-p gradient)
  (declare (ignore x new-x-p))
  (dotimes (i n)
    (setf (array-ref gradient i) 0.0d0))
  t)

(defun %default-objective-function (n x new-x-p)
  (declare (ignore n x new-x-p))
  (values t 0d0))

(defun solve-ipopt-prob-with-constraints (constraints
                                          &optional
                                            orig-vars
                                            orig-objective-goal
                                            orig-objective-function)
  (let* ((vars (remove-if #'odo:assigned-p
                          (union orig-vars
                                 (reduce #'union constraints
                                         :key #'odo-predicate/scope
                                         :initial-value nil))))
         (var-array (make-array (length vars) :initial-contents vars))
         (var-ht (make-hash-table :test #'eq :size (length var-array)))
         (var-name-ht (make-hash-table :test #'equal :size (length var-array)))
         (lbs (mapcar (compose (rcurry #'coerce 'double-float) #'min-val) vars))
         (ubs (mapcar (compose (rcurry #'coerce 'double-float) #'max-val) vars))
         (c-lbs nil)
         (c-ubs nil)
         (num-non-zero-jacobian-elements 0)
         objective-function
         objective-gradient
         (jacobian-non-zero-elements nil)
         (jacobian-snippets nil)
         (eval-snippets nil)
         (constraint-id 0)
         (ipopt-problem nil)
         (starting-point (make-array (length vars)
                                     :initial-element 0d0
                                     :element-type 'double-float)))
    ;; populate the var-ht
    (loop
       :for v :across var-array
       :for idx :upfrom 0
       :do
       (setf (gethash v var-ht) idx)
       (setf (gethash (odo:name v) var-name-ht) idx))

    (setf objective-function (if orig-objective-function
                                 (make-objective-function
                                  orig-objective-goal orig-objective-function var-name-ht)
                                 #'%default-objective-function))
    (setf objective-gradient  (if orig-objective-function
                                  (make-objective-gradient
                                   orig-objective-goal orig-objective-function var-name-ht)
                                  #'default-objective-gradient))
    ;; Process all the constraints.
    (dolist (c constraints)
      (multiple-value-bind (c-lb c-ub c-jacob-non-zero c-jacobian-non-zero-elements
                                 c-jacobian-snippet c-eval-snippet)
          (process-constraint (odo-predicate/type c) c constraint-id var-ht starting-point)
        (when c-lb
          (push c-lb c-lbs)
          (push c-ub c-ubs)
          (incf num-non-zero-jacobian-elements c-jacob-non-zero)
          (push c-jacobian-non-zero-elements jacobian-non-zero-elements)
          (incf constraint-id)
          (push c-jacobian-snippet jacobian-snippets)
          (push c-eval-snippet eval-snippets))))
    (nreversef c-lbs)
    (nreversef c-ubs)
    (nreversef jacobian-non-zero-elements)
    (nreversef jacobian-snippets)
    (nreversef eval-snippets)
    (log:trace c-lbs)
    (log:trace c-ubs)
    (setf ipopt-problem (make-ipopt-problem (length vars)
                                            lbs ubs
                                            constraint-id
                                            c-lbs c-ubs
                                            num-non-zero-jacobian-elements
                                            objective-function
                                            objective-gradient
                                            (make-constraint-fun eval-snippets)
                                            (make-jacobian-fun jacobian-snippets)
                                            (make-jacobian-structure-fun jacobian-non-zero-elements)))
    (multiple-value-bind (solution-array objective-value result-status)
        (solve-ipopt-problem ipopt-problem starting-point)
      (declare (ignore objective-value))
      (case result-status
        ((:solve-succeeded :solved-to-acceptable-level :feasible-point-found)
         (loop :for var :in vars
            :do ;;(break "~S=~S" var (aref solution-array (gethash var var-ht)))
            (assert! var := (aref solution-array (gethash var var-ht))))
         t)
        ((:infeasible-problem-detected)
         nil)))))

(pushnew :opsat-v3/ipopt *features*)
