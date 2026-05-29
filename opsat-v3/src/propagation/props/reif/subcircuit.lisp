(uiop:define-package #:opsat-v3/propagation/props/reif/subcircuit
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/subcircuit/all
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:import-from #:odo
                #:assigned-p
                #:assigned-value))

(in-package #:opsat-v3/propagation/props/reif/subcircuit)

(defsection @opsat-v3-dev/propagation/props/reif/subcircuit (:title "Subcircuit Reif")
  "placeholder"
  (make-predicate/subcircuit function))

(define-predicate subcircuit-pred
    (vars nil :type :variable-vector :read-only t)
  (sparse-vector-indices nil :type :constant-vector :read-only t))

(defun make-predicate/subcircuit (vars sparse-vector-indices)
  (make-subcircuit-pred :vars vars
                        :sparse-vector-indices (if sparse-vector-indices
                                                   sparse-vector-indices
                                                   (coerce (iota (length vars)) 'vector))))

(defun find-first-non-self-pointer (vars)
  (iter (for v :in-opsat-v3-xvector vars)
        (for idx :upfrom 0)
        (unless (= idx (odo:assigned-value v))
          (return idx))))

(define-predicate-state-checker (subcircuit-pred) ()
  (cond
    ((xsome (lambda (v)
              (null (var-base/active-p v)))
            -vars-)
     ;; Any variable is inactive, we're inactive.
     :inactive)
    ((xevery #'odo:assigned-p -vars-)
     (let ((visited (loop
                      :with first := t
                      :with pool := nil
                      :for v := (xref -vars- (find-first-non-self-pointer -vars-))
                        :then (xref -vars- (odo:assigned-value v))
                      :until (member v pool :test #'eq)
                      :do (if first
                              (setf first nil)
                              (push v pool))
                      :finally (return pool)))
           (self-pointers (iter (for v :in-opsat-v3-xvector -vars-)
                                (for idx :upfrom 0)
                                (when (= idx (odo:assigned-value v))
                                  (collect v)))))

       (if (= (length (union visited self-pointers :test #'eq))
              (xlength -vars-))
           :sat
           :unsat)))
    (t
     :unknown)))

(define-predicate-subscriber ((pred subcircuit-pred) prop)
  (iter (for v :in-opsat-v3-xvector -vars-)
        (subscribe! -constraint-system- v prop :value)))

(define-predicate-propagator-maker ((pred subcircuit-pred) negated-p)
    ()
  (when negated-p
    (error "Can't propagate a negated subcircuit!"))
  (make-propagator/subcircuit (copy-xvector -vars- :unbox t)
                              -sparse-vector-indices-))
