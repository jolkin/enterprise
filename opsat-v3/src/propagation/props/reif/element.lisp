(uiop:define-package #:opsat-v3/propagation/props/reif/element
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/element/all
          #:opsat-v3/propagation/props/reif/equality
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:import-from #:odo
                #:assigned-p
                #:assigned-value))

(in-package #:opsat-v3/propagation/props/reif/element)

(defsection @opsat-v3-dev/propagation/props/reif/element (:title "Element Reif")
  "placeholder"
  (make-predicate/element function))

(define-predicate element-pred
  (elements nil :type :variable-or-constant-vector :read-only t)
  (index-var nil :type :variable :read-only t)
  (value nil :type :variable-or-constant :read-only t)
  (sparse-vector-indices nil :type :constant-vector :read-only t))

(defun make-predicate/element (elements index value sparse-vector-indices)
  (if (var-base-p index)
      (make-element-pred :elements elements
                         :index-var index
                         :value value
                         :sparse-vector-indices (or sparse-vector-indices
                                                    (coerce (iota (length elements)) 'vector)))
      (make-predicate/equality (aref elements index) value)))

(define-predicate-state-checker (element-pred) ()
  (cond
    ((or (not (var-base/active-p -index-var-))
         (not (safe-var-base/active-p -value-)))
     :inactive)
    ((odo:assigned-p -index-var-)
     (let ((index-value (odo:assigned-value -index-var-)))
       (cond
         ((var-base-p (xref -elements- index-value))
          (reif-test-eq/bound (xref -elements- index-value)
                              -value-))
         ((var-base-p -value-)
          (reif-test-eq/bound -value- (xref -elements- index-value)))
         (t
          (if (= -value- (xref -elements- index-value))
              :sat
              :unsat)))))
    (t
     :unknown)))

(define-predicate-subscriber ((pred element-pred) prop)
  (iter (for v :in-opsat-v3-xvector -elements-)
        (when (var-base-p v)
          (subscribe! -constraint-system- v prop :bound)))
  (when (var-base-p -value-)
    (subscribe! -constraint-system- -value- prop :bound))
  (subscribe! -constraint-system- -index-var- prop :value))

(define-predicate-propagator-maker ((pred element-pred) negated-p) ()
  (when negated-p
    (error "Can't propagate a negated element!"))
  (make-propagator/element (copy-xvector -elements- :unbox t)
                           -index-var-
                           -value-
                           -sparse-vector-indices-))
