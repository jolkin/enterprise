(uiop:define-package #:opsat-v3/propagation/props/reif/normal-cdf-eq
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/normal-cdf-eq/all
          #:opsat-v3/propagation/props/normal-cdf-neq/all
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/utils/normal)
  (:import-from #:odo
                #:assigned-p
                #:assigned-value))

(in-package #:opsat-v3/propagation/props/reif/normal-cdf-eq)

(defsection @opsat-v3-dev/propagation/props/reif/normal-cdf-eq (:title "Normal-Cdf-Eq Reif")
  "placeholder"
  (make-predicate/normal-cdf-eq function))

(define-predicate normal-cdf-eq-pred
  (mu nil :type :real :read-only t)
  (sigma nil :type :real :read-only t)
  (var nil :type :variable :read-only t)
  (right nil :type :variable :read-only t))

(defun make-predicate/normal-cdf-eq (mu sigma var right)
  (make-normal-cdf-eq-pred :mu mu
                           :sigma sigma
                           :var var
                           :right right))

(define-predicate-state-checker (normal-cdf-eq-pred) ()
  (cond
    ((or (not (var-base/active-p -var-))
         (not (var-base/active-p -right-)))
     :inactive)
    ((and (odo:assigned-p -var-)
          (odo:assigned-p -right-)
          (= (gaussian-cdf (odo:assigned-value -var-) -mu- -sigma-)
             (odo:assigned-value -right-)))
     :sat)
    (t
     :unknown)))

(define-predicate-subscriber ((pred normal-cdf-eq-pred) prop)
  (subscribe! -constraint-system- -var- prop :value)
  (subscribe! -constraint-system- -right- prop :value))

(define-predicate-propagator-maker ((pred normal-cdf-eq-pred) negated-p)
    ()
  (if negated-p
      (make-propagator/normal-cdf-neq -mu- -sigma- -var- -right-)
      (make-propagator/normal-cdf-eq -mu- -sigma- -var- -right-)))
