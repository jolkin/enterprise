(uiop:define-package #:opsat-v3/propagation/props/reif/circuit
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/circuit/all
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:import-from #:odo
                #:assigned-p
                #:assigned-value))

(in-package #:opsat-v3/propagation/props/reif/circuit)

(defsection @opsat-v3-dev/propagation/props/reif/circuit (:title "Circuit Reif")
  "placeholder"
  (make-predicate/circuit function))

(define-predicate circuit-pred
  (vars nil :type :variable-vector :read-only t)
  (sparse-vector-indices nil :type :constant-vector :read-only t))

(defun make-predicate/circuit (vars sparse-vector-indices)
  (make-circuit-pred :vars vars
                     :sparse-vector-indices (if sparse-vector-indices
                                                sparse-vector-indices
                                                (coerce (iota (length vars)) 'vector))))

(define-predicate-state-checker (circuit-pred) ()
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
                        :for v := (xref -vars- 0) :then (xref -vars- (odo:assigned-value v))
                        :until (member v pool :test #'eq)
                        :do (if first
                                (setf first nil)
                                (push v pool))
                        :finally (return pool))))
        (if (= (length visited) (xlength -vars-))
            :sat
            :unsat)))
    (t
     :unknown)))

(define-predicate-subscriber ((pred circuit-pred) prop)
  (iter (for v :in-opsat-v3-xvector -vars-)
        (subscribe! -constraint-system- v prop :value)))

(define-predicate-propagator-maker ((pred circuit-pred) negated-p)
    ()
  (when negated-p
    (error "Can't propagate a negated circuit!"))
  (make-propagator/circuit (copy-xvector -vars- :unbox t)
                           -sparse-vector-indices-))
