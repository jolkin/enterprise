(uiop:define-package #:opsat-v3/subsolvers/temporal-networks/compute-relaxation
    (:use #:cl
          #:opsat-v3/odo/csp-view
          #:opsat-v3/subsolvers/temporal-networks/common
          #:opsat-v3/odo/relaxation)
  (:import-from #:num-opt)
  (:import-from #:odo)
  (:import-from #:probability-distribution
                #:normal-distribution)
  (:export #:process-conflicts
           #:compute-continuous-relaxations
           #:compute-continuous-relaxations-with-risk-allocation))

(in-package #:opsat-v3/subsolvers/temporal-networks/compute-relaxation)

(defun process-conflicts (state-space)
  (loop :with it := (odo:state-space-iterator
                     (make-csp-view-from-state
                      state-space :default-view-type :canonical))
     :until (odo:it-done it)
     :for var := (odo:it-next it)
     :for conflict := (odo:annotation var :conflict)
     :if (and conflict
              (odo:assigned-value var))
     :collect conflict))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Compute continuous relaxations
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun compute-continuous-relaxations (conflicts)
  "Computes continuous relaxation that resolve the set of CONFLICTS.
   Returns: + Hash table that maps (stc bound-type) to a positive value
            + Cost"
  (let* ((problem (make-instance 'num-opt:num-opt-problem :name :relaxation))
         (objective (make-instance 'num-opt:linear-objective :maximize? nil))
         solver
         return-status
         ;; Mapping of variables
         (constraint2var nil))
    ;; Add conflicts in the problem
    (loop :for conflict :in conflicts
       :for delta := (get-conflict-delta conflict)
       :for linear-constraint := (make-instance 'num-opt:linear-constraint
                                                ;; NOTE: Add some epsilon for numerical stability
                                                :lower-bound (+ delta 0.000001))
       :do (loop :for stc-bound-pair-sign :in conflict
              :for stc := (first stc-bound-pair-sign)
              :for contingent-p := (typep (odo:type stc)
                                          'odo:contingent-constraint)
              :for lb-relaxable := (odo:annotation stc :lb-relaxable-p)
              :for lb-cost-ratio := (or (odo:annotation stc :lb-cost-ratio) 0)
              :for ub-relaxable := (odo:annotation stc :ub-relaxable-p)
              :for ub-cost-ratio := (or (odo:annotation stc :ub-cost-ratio) 0)
              :for bound-type := (second stc-bound-pair-sign)
              :for sign := (third stc-bound-pair-sign)
              :do (assert (odo:constraint-p stc))
              (assert (member bound-type (list :LB :UB)))
              ;; See if constraint is relaxable
              (when (or (and lb-relaxable (eql bound-type :LB))
                        (and ub-relaxable (eql bound-type :UB)))
                ;; Ensure variable
                (let ((stc-bound-pair (cons stc bound-type)))
                  (unless (assoc-value-constraint-bound constraint2var stc-bound-pair)
                    (let ((var (if contingent-p
                                   (make-instance 'num-opt:continuous-variable
                                                  :lower-bound -100000
                                                  :upper-bound 0)
                                   (make-instance 'num-opt:continuous-variable
                                                  :lower-bound 0
                                                  :upper-bound 100000))))
                      ;; Record in mapping
                      (push (cons stc-bound-pair var) constraint2var)
                      ;; Add variable to problem
                      (num-opt:add-variable! problem var)
                      ;; Add cost to objective function
                      (setf (num-opt:linear-coefficient objective var)
                            (* (if (eql bound-type :LB)
                                   lb-cost-ratio
                                   ub-cost-ratio)
                               (if contingent-p -1 1)))))
                  (let ((var (assoc-value-constraint-bound constraint2var stc-bound-pair)))
                    ;; Add coefficients to constraint
                    (if (member sign (list :+ :-))
                        ;; Conflict from dynamic control checking
                        (setf (num-opt:linear-coefficient linear-constraint var)
                              (+ (num-opt:linear-coefficient linear-constraint var)
                                 (* (if (eql sign :+) 1 -1)
                                    (if (eql bound-type :UB) 1 -1))))
                        ;; Conflict from strong control or consistency
                        (setf (num-opt:linear-coefficient linear-constraint var)
                              (+ (num-opt:linear-coefficient linear-constraint var)
                                 (if contingent-p -1 1))))))))
           ;; Add linear-constraint to problem
           (num-opt:add-constraint! problem linear-constraint))
    ;; Make sure relaxation for contingent constraint still preserve upper-bound >= lower-bound
    (loop :with added := (make-hash-table)
          :for (stc-bound-pair . var) :in constraint2var
          :for constraint := (car stc-bound-pair)
          :for contingent-p := (typep (odo:type constraint)
                                      'odo:contingent-constraint)
          :if (and contingent-p
                   (null (gethash constraint added)))
            :do (let* ((ub-var (assoc-value-constraint-bound constraint2var (cons constraint :UB)))
                       (lb-var (assoc-value-constraint-bound constraint2var (cons constraint :LB)))
                       (lb (lower-bound constraint))
                       (ub (upper-bound constraint))
                       (linear-constraint (make-instance 'num-opt:linear-constraint
                                                         ;; NOTE: Add some epsilon for numerical stability
                                                         :upper-bound (- (- ub lb)
                                                                         0.000001))))
                  (when ub-var
                    (setf (num-opt:linear-coefficient linear-constraint ub-var) -1))
                  (when lb-var
                    (setf (num-opt:linear-coefficient linear-constraint lb-var) -1))
                  (num-opt:add-constraint! problem linear-constraint)
                  (setf (gethash constraint added) t)))
    ;; Solve the problem
    (setf (num-opt:objective problem) objective)
    (cond
      ((num-opt:solver-available-p 'num-opt:cplex-solver)
       (setf solver (make-instance 'num-opt:cplex-solver :problem problem)))
      ((num-opt:solver-available-p 'num-opt:lpsolve-solver)
       (setf solver (make-instance 'num-opt:lpsolve-solver :problem problem)))
      (t
       (error "Unable to find a linear solver to use")))
    (setf return-status (num-opt:solve solver))
    (if (or (equal return-status num-opt:+status-optimal+)
            (equal return-status num-opt:+status-numeric-best+))
        ;; Successfully found relaxation
        (let ((sol (num-opt:get-solution solver))
              (constraint2relaxation nil))
          (loop :for pair :in constraint2var
                :for stc-bound-type := (car pair)
                :for stc := (car stc-bound-type)
                :for var := (cdr pair)
                :do (push (cons stc-bound-type (num-opt:assignment sol var))
                          constraint2relaxation))
          (values t (make-temporal-relaxation constraint2relaxation) (num-opt:objective-value sol)))
        ;; Relaxation cannot be found
        (values nil nil nil))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Compute risk allocation & continuous relaxations
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun compute-continuous-relaxations-with-risk-allocation (conflicts tcs cc)
  "Computes continuous relaxation that resolve the set of CONFLICTS.
   Returns: + Hash table that maps (stc bound-type) to a positive value
            + Risk allocation
            + Cost"
  (let* ((problem (make-instance 'num-opt:num-opt-problem :name :relaxation-with-risk-allocation))
         solver
         return-status
         cc-var
         (objective-expr 0)
         ;; Mapping of variables
         (constraint2var nil)
         (initial-point-ht (make-hash-table)))
    ;; Fill in risk allocation variables
    (let ((cc-allocations nil))
      (loop :for tc :in tcs
            :if (prob-dur-operator-p tc)
              :do (let ((dist (distribution tc))
                        (lb-var (make-instance 'num-opt:continuous-variable
                                               :lower-bound 0
                                               :upper-bound 100000))
                        (ub-var (make-instance 'num-opt:continuous-variable
                                               :lower-bound 0
                                               :upper-bound 100000)))
                    (assert (equalp (string 'normal) (string (car dist))) ()
                            "Currently, pstn subsolver with relaxation only takes probabilistic durations with normal distribution.")
                    (destructuring-bind (dist-type mean-symbol mean variance-symbol variance) dist
                      (declare (ignore dist-type))
                      (assert (and (equal mean-symbol :mean)
                                   (equal variance-symbol :variance)))
                      (push (cons (cons tc :LB) lb-var) constraint2var)
                      (setf (gethash lb-var initial-point-ht) (max 0 (- mean (* 2 (sqrt variance)))))
                      (push (cons (cons tc :UB) ub-var) constraint2var)
                      (setf (gethash ub-var initial-point-ht) (max 0 (+ mean (* 2 (sqrt variance)))))
                      ;; Add risk allocation variables to problem
                      (num-opt:add-variable! problem lb-var)
                      (num-opt:add-variable! problem ub-var)
                      (let ((lc (make-instance 'num-opt:expression-constraint
                                                :expression (num-opt:e- ub-var lb-var)
                                                :lower-bound 0)))
                        (num-opt:add-constraint! problem lc))
                      (let ((dist-obj (make-instance 'normal-distribution
                                                     :mean mean
                                                     :variance variance)))
                        ;; Add risk allocation to sum
                        (push (num-opt:e- 1 (num-opt:e- (num-opt:ecdf dist-obj ub-var)
                                                        (num-opt:ecdf dist-obj lb-var)))
                              cc-allocations)))))
      ;; Add chance constraint
      (if (odo:annotation cc :relaxable-p)
          (let ((cost-ratio (odo:annotation cc :cost-ratio)))
            (setf cc-var (make-instance 'num-opt:continuous-variable
                                        :lower-bound 0
                                        :upper-bound (- 1 (odo:failure-probability cc))))
            (setf (gethash cc-var initial-point-ht) 0)
            (num-opt:add-variable! problem cc-var)
            (num-opt:add-constraint!
             problem
             (make-instance 'num-opt:expression-constraint
                            :expression (num-opt:e- (apply #'num-opt:e+ cc-allocations)
                                                     cc-var)
                             :upper-bound (odo:failure-probability cc)))
            (setf objective-expr (num-opt:e+ objective-expr
                                             (num-opt:e* cost-ratio cc-var))))
          (num-opt:add-constraint! problem
                                   (make-instance 'num-opt:expression-constraint
                                                  :expression (apply #'num-opt:e+ cc-allocations)
                                                  :upper-bound (odo:failure-probability cc)))))
    ;; Add conflicts in the problem
    (loop :for conflict :in conflicts
          :do (let ((delta 0)
                    (coeff-map (make-hash-table :test #'equalp)))
                (loop :for stc-bound-pair-sign :in conflict
                      :for stc := (first stc-bound-pair-sign)
                      :for contingent-p := (typep (odo:type stc)
                                                  'odo:contingent-constraint)
                      :for lb-relaxable := (odo:annotation stc :lb-relaxable-p)
                      :for lb-cost-ratio := (or (odo:annotation stc :lb-cost-ratio) 0)
                      :for ub-relaxable := (odo:annotation stc :ub-relaxable-p)
                      :for ub-cost-ratio := (or (odo:annotation stc :ub-cost-ratio) 0)
                      :for bound-type := (second stc-bound-pair-sign)
                      :for sign := (third stc-bound-pair-sign)
                      :do (assert (odo:constraint-p stc))
                          (assert (member bound-type (list :LB :UB)))
                          ;; See if constraint is relaxable
                          (when (or (and lb-relaxable (eql bound-type :LB))
                                    (and ub-relaxable (eql bound-type :UB)))
                            ;; Ensure variable
                            (let ((stc-bound-pair (cons stc bound-type)))
                              (unless (assoc-value-constraint-bound constraint2var stc-bound-pair)
                                (let ((var (if contingent-p
                                               (make-instance 'num-opt:continuous-variable
                                                              :lower-bound -100000
                                                              :upper-bound 0)
                                               (make-instance 'num-opt:continuous-variable
                                                              :lower-bound 0
                                                              :upper-bound 100000))))
                                  ;; Record in mapping
                                  (push (cons stc-bound-pair var) constraint2var)
                                  (setf (gethash var initial-point-ht) 0)
                                  ;; Add variable to problem
                                  (num-opt:add-variable! problem var)
                                  ;; Add cost to objective function
                                  (setf objective-expr
                                        (num-opt:e+ objective-expr
                                                    (num-opt:e* (* (if (eql bound-type :LB)
                                                                       lb-cost-ratio
                                                                       ub-cost-ratio)
                                                                   (if contingent-p -1 1))
                                                                var)))))
                              (let ((var (assoc-value-constraint-bound constraint2var stc-bound-pair)))
                                ;; Add coefficients to constraint
                                (if (member sign (list :+ :-))
                                    ;; Conflict from dynamic control checking
                                    (setf (gethash var coeff-map)
                                          (+ (gethash var coeff-map 0)
                                             (* (if (eql sign :+) 1 -1)
                                                (if (eql bound-type :UB) 1 -1))))
                                    ;; Conflict from strong control or consistency
                                    (setf (gethash var coeff-map)
                                          (+ (gethash var coeff-map 0)
                                             (if contingent-p -1 1)))))))
                          ;; See if constraint is prob duration
                          (if (prob-dur-operator-p stc)
                              ;; Add allocated bound to constraint
                              (let ((var (assoc-value-constraint-bound constraint2var (cons stc bound-type))))
                                (assert var)
                                (setf (gethash var coeff-map)
                                      (+ (gethash var coeff-map 0)
                                         (if (member sign (list :+ :-))
                                             (if (eql sign :+) 1 -1)
                                             (if (eql bound-type :UB) -1 1)))))
                              ;; Add original stc bound value
                              (let ((final-sign (or (when sign
                                                      (if (eql sign :+)
                                                          1
                                                          -1))
                                                    (if (or (and (eql bound-type :LB)
                                                                 contingent-p)
                                                            (and (eql bound-type :UB)
                                                                 (not contingent-p)))
                                                        1
                                                        -1))))
                                (if (eql bound-type :LB)
                                    (setf delta (+ delta (* (lower-bound stc)
                                                            final-sign)))
                                    (setf delta (+ delta (* (upper-bound stc)
                                                            final-sign)))))))
                ;; Add linear-constraint to problem
                (let* ((terms (loop :for key :being :the hash-keys :in coeff-map
                                      :using (hash-value val)
                                    :collect (num-opt:e* key val)))
                       (linear-constraint (make-instance 'num-opt:expression-constraint
                                                          :expression (apply #'num-opt:e+ terms)
                                                          ;; NOTE: Add some epsilon for numerical stability
                                                          :lower-bound (+ (- delta) 0.000001))))
                  ;; (format t "~A >= ~A~%"
                  ;;         (loop :for key :being :the hash-keys :in coeff-map
                  ;;                 :using (hash-value val)
                  ;;               :collect (let ((tmp (alexandria:rassoc-value constraint2var key)))
                  ;;                          (list '* (cons (odo:name (car tmp)) (cdr tmp)) val)))
                  ;;         (- delta))
                  (num-opt:add-constraint! problem linear-constraint))))
    ;; Make sure relaxation for contingent constraint still preserve upper-bound >= lower-bound
    (loop :with added := (make-hash-table)
          :for (stc-bound-pair . var) :in constraint2var
          :for constraint := (car stc-bound-pair)
          :for contingent-p := (typep (odo:type constraint)
                                      'odo:contingent-constraint)
          :if (and contingent-p
                   (stc-operator-p constraint)
                   (null (gethash constraint added)))
            :do (let* ((ub-var (assoc-value-constraint-bound constraint2var (cons constraint :UB)))
                       (lb-var (assoc-value-constraint-bound constraint2var (cons constraint :LB)))
                       (lb (lower-bound constraint))
                       (ub (upper-bound constraint))
                       (linear-constraint (make-instance 'num-opt:expression-constraint
                                                          :expression (num-opt:e+
                                                                                (if ub-var
                                                                                    (num-opt:e* -1 ub-var)
                                                                                    0)
                                                                                (if lb-var
                                                                                    (num-opt:e* -1 lb-var)
                                                                                    0))
                                                          ;; NOTE: Add some epsilon for numerical stability
                                                          :upper-bound (- (- ub lb)
                                                                          0.000001))))
                  (num-opt:add-constraint! problem linear-constraint)
                  (setf (gethash constraint added) t)))
    ;; Solve the problem
    (setf (num-opt:objective problem)
          (make-instance 'num-opt:expression-objective
                          :expression objective-expr :maximize? nil))
    (cond
      ((num-opt:solver-available-p 'num-opt:ipopt-solver)
       (setf solver (make-instance 'num-opt:ipopt-solver :problem problem)))
      (t
       (error "Unable to find a nonlinear solver to use")))
    (setf return-status (num-opt:solve solver
                                       :initial-point (num-opt:make-hash-table-grounding initial-point-ht)))
    (if (or (equal return-status num-opt:+status-optimal+)
            (equal return-status num-opt:+status-numeric-best+))
        ;; Successfully found relaxation and risk allocations
        (let ((sol (num-opt:get-solution solver))
              (constraint2relaxation nil)
              (chance-constraint2relaxation nil)
              (risk-allocation (make-hash-table :test #'equalp)))
          (loop :for pair :in constraint2var
                :for stc-bound-type := (car pair)
                :for stc := (car stc-bound-type)
                :for var := (cdr pair)
                :do (if (prob-dur-operator-p stc)
                        (setf (gethash (cons (odo:name stc) (cdr stc-bound-type)) risk-allocation)
                              (num-opt:assignment sol var))
                        (push (cons stc-bound-type (num-opt:assignment sol var))
                              constraint2relaxation)))
          (when cc-var
            (push (cons cc (num-opt:assignment sol cc-var))
                  chance-constraint2relaxation))
          (values t
                  (make-temporal-and-chance-constraint-relaxation
                   constraint2relaxation chance-constraint2relaxation)
                  risk-allocation
                  (num-opt:objective-value sol)))
        ;; Relaxation cannot be found
        (values nil nil nil))))



(defun get-conflict-delta (conflict)
  "Return the sum that relaxations need to fulfill"
  (let ((sum 0))
    (loop :for stc-bound-pair-sign :in conflict
       :for stc := (first stc-bound-pair-sign)
       :for bound-type := (second stc-bound-pair-sign)
       :for sign := (third stc-bound-pair-sign)
       :do (assert (odo:constraint-p stc))
       (assert (member bound-type (list :LB :UB)))
       (let* ((contingent-p (typep (odo:type stc)
                                   'odo:contingent-constraint))
              (stc-expr (get-stc stc))
              (final-sign (or (when sign
                                (if (eql sign :+)
                                    1
                                    -1))
                              (if (or (and (eql bound-type :LB)
                                           contingent-p)
                                      (and (eql bound-type :UB)
                                           (not contingent-p)))
                                  1
                                  -1))))

         (if (eql bound-type :LB)
             (setf sum (+ sum (* (odo:argument-value
                                  stc-expr 'lower-bound)
                                 final-sign)))
             (setf sum (+ sum (* (odo:argument-value
                                  stc-expr 'upper-bound)
                                 final-sign))))))
    (assert (< sum 0))
    (- sum)))

(defun get-stc (constraint)
  "Get the right stc constraint if CONSTRAINT is reif constraint,
   directly return constraint if it is stc."
  (if (reif-operator-p constraint)
      (let ((right (odo:argument-value (odo:expression constraint) 'right)))
        (assert (stc-operator-p right))
        right)
      (progn
        (assert (stc-operator-p constraint))
        (odo:expression constraint))))

(defun assoc-value-constraint-bound (alist key)
  (alexandria:assoc-value alist key :test #'constraint-bound-type-comparator))

(defun constraint-bound-type-comparator (a b)
  (and ;; constraint the same
   (equal (odo:name (car a)) (odo:name (car b)))
   ;; bound type the same
   (eql (cdr a) (cdr b))))
