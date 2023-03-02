(in-package #:rubato/hierarchical)

(defparameter *max-level-2-rounds* 10)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; HELPER FUNCTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun make-initial-point-ht (ra-vars)
  (let ((initial-point-ht (make-hash-table :test #'eql)))
    (dolist (rv ra-vars)
      (setf (gethash rv initial-point-ht) (ra-var/initial-point rv)))
    initial-point-ht))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun map-ra-assignment-into-stnu! (assignment-ht stnu! ra-maps)
  (declare (ignore stnu!))
  (iter
    (for (rv value) in-hashtable assignment-ht)
    (with-slots (ra-vars<=>stnu) ra-maps
      (destructuring-bind (constraint bound-kw)
          (bimap/map-forward ra-vars<=>stnu rv)
        (ecase bound-kw
          (:lb (setf (lower-bound constraint) value))
          (:ub (setf (upper-bound constraint) value)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun count-path-ra-weight (path ra-maps)
  (let ((var-coeff-ht (make-hash-table :test #'eql))
        (constant 0))
    (dolist (edge (path/edges path))
      (with-slots (constraint bound direction weight) edge
        (etypecase constraint
          (simple-contingent-temporal-constraint
           (let ((rv (bimap/map-backward (ra-vars<=>stnu ra-maps)
                                         `(,constraint ,bound)))
                 (increment (ecase direction (:+ 1)
                                             (:- -1))))
             (symbol-macrolet ((rv-hash (gethash rv var-coeff-ht)))
               (multiple-value-bind (coeff present-p) rv-hash
                 (declare (ignore coeff))
                 (if (not present-p)
                     (setf rv-hash increment)
                     (incf rv-hash increment))))))
          (simple-temporal-constraint
           (incf constant weight)))))
    (values var-coeff-ht constant)))

(defun map-path-weight-into-ra-space (path ra-maps)
  (multiple-value-bind (var-coeff-ht constant)
      (count-path-ra-weight path ra-maps)
    (iter
      (for (v c) in-hashtable var-coeff-ht)
      (unless (eql c 0)
        (collect v into var-list)
        (collect c into coeff-list))
      (finally (return `(:+ ,(if (null var-list)
                                 0
                                 `(:linear ,var-list ,coeff-list))
                            ,constant))))))

(defun express-negative-path-weight-in-ra-space (path ra-maps)
  (destructuring-bind (plus-op linear-expression constant)
      (map-path-weight-into-ra-space path ra-maps)
    (assert (eql plus-op :+))
    `(:< ,linear-expression ,(- 0 constant))))

(defgeneric map-cycle-conflict-into-ra-space (nc ra-maps))

(defmethod map-cycle-conflict-into-ra-space ((nc cycle) ra-maps)
  (express-negative-path-weight-in-ra-space nc ra-maps))

(defmethod map-cycle-conflict-into-ra-space ((srnc semi-reducible-cycle)
                                             ra-maps)
  (let ((cycle-ra-expression (call-next-method))
        (extension-subpaths (srcycle/extensions srnc)))
    (if (null extension-subpaths)
        cycle-ra-expression
        `(:and ,cycle-ra-expression
               ,@(mapcar (rcurry #'express-negative-path-weight-in-ra-space
                                 ra-maps)
                         extension-subpaths)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun record-negative-cycle-and-resolution! (nc nc-ra nc-ra-res nc-maps!)
  (with-slots (negcycles
               negcycles-ra
               negcycles-ra-resolutions
               nc<=>nc-ra
               nc-ra<=>nc-res)
      nc-maps!
    (push nc negcycles)
    (push nc-ra negcycles-ra)
    (push nc-ra-res negcycles-ra-resolutions)
    (bimap/add-mapping! nc<=>nc-ra :key nc :value nc-ra)
    (bimap/add-mapping! nc-ra<=>nc-res :key nc-ra :value nc-ra-res)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; MAIN FUNCTION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun run-level-2-subroutine (pstn ra-vars rcc given-constraints
                               stnu! ra-maps
                               &key (policy-type :static))
  (declare (ignore pstn))
  (iter
    (with solver-constraints = `(,rcc ,@given-constraints))
    (with initial-point-ht = (make-initial-point-ht ra-vars))
    (with nc-maps! = (make-negative-cycle-mappings))

    (for round from 1)
    ;; (format t "~%        level 2 round ~a" round)

    ;; Query the solver on the given and learned risk allocation
    ;; constraints. Stop if infeasible.
    (for (values solutionp assignment-ht infeasible-constraints) =
         (call-nonlinear-solver ra-vars solver-constraints initial-point-ht))
    ;; (format t "  --->  nonlinear solver returned")
    (unless (and solutionp
                 (< round *max-level-2-rounds*))
      ;; (format t "  --->  with no solution")
      (return-from run-level-2-subroutine
                   (values :infeasible
                           nil nil
                           infeasible-constraints
                           nil nil nil
                           nc-maps!)))

    ;; Formulate and send an STNU subproblem to Level 1. Return if
    ;; controllable.
    (map-ra-assignment-into-stnu! assignment-ht stnu! ra-maps)
    (for (values controllablep policy nc) =
         (run-level-1-subroutine stnu! :policy-type policy-type))
    (when controllablep
      (return-from run-level-2-subroutine
                   (values :valid
                           assignment-ht policy
                           nil
                           nil nil nil
                           nc-maps!)))

    ;; (format t "  --->  but STNU uncontrollable")

    ;; Translate the Level 1 STNU conflict into a Level 2 risk
    ;; allocation expression. Then generate its resolution. If it's
    ;; unconditional, add it to the constraint program and repeat.
    ;; Otherwise report the disjunctive conflict resolution.
    (for nc-ra = (map-cycle-conflict-into-ra-space nc ra-maps))
    (for nc-ra-res = (negate-expression nc-ra))
    (cond
      ((expression/linear-inequality-p nc-ra-res)
       (record-negative-cycle-and-resolution! nc nc-ra nc-ra-res nc-maps!)
       (push nc-ra-res solver-constraints))
      ((expression/disjunction-p nc-ra-res)
       (return-from run-level-2-subroutine
                    (values :srnc-conflict
                            assignment-ht nil
                            nil
                            nc nc-ra nc-ra-res
                            nc-maps!)))
      (t
       (error "Invalid type of constraint as a conflict resolution.")))))
