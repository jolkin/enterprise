(uiop:define-package #:opsat-v3/propagation/props/reif/variable-active
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/variable-active/all
          #:opsat-v3/propagation/props/variable-inactive/all
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs))

(in-package #:opsat-v3/propagation/props/reif/variable-active)

(defsection @opsat-v3-dev/propagation/props/reif/variable-active
    (:title "Variable active reif")
  "placeholder"
  (make-predicate/variable-active function))

(define-predicate variable-active-pred
  (variable nil :type :variable :read-only t))

(defun make-predicate/variable-active (variable)
  (make-variable-active-pred :variable variable))

(define-predicate-state-checker (variable-active-pred) ()
  (ecase (var-base/active-p -variable-)
    (t
     :sat)
    ((nil)
     :unsat)
    (:unknown
     :unknown)))

(define-predicate-propagator-maker ((pred variable-active-pred) negated-p) ()
  (if negated-p
      (make-propagator/variable-inactive -variable-)
      (make-propagator/variable-active -variable-)))

(define-predicate-subscriber ((pred variable-active-pred) prop)
  (subscribe! -constraint-system- -variable- prop :activation))
