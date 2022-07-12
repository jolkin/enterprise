(uiop:define-package #:opsat-v3/propagation/props/reif/flah-reif
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo
                #:assigned-p
                #:assigned-value))

(in-package #:opsat-v3/propagation/props/reif/flah-reif)

(defsection @opsat-v3-dev/propagation/props/reif/flah-reif (:title "Flah Reif")
  "placeholder"
  (make-propagator/flah-reif function))

(define-propagator flah-reif
  (guard-var nil :type :variable :read-only t)
  (predicate nil :type :predicate :read-only t)
  (guard-negated-p nil :type :boolean :read-only t))

(define-propagation-method ((p flah-reif))
    ()
  (cond
    ;; if the guard is satisfied or inactive, we are subsumed and don't need to
    ;; do anything else
    ((and (odo:assigned-p -guard-var-)
          (ecase (odo:assigned-value -guard-var-)
            (t
             (not -guard-negated-p-))
            ((nil)
             -guard-negated-p-)
            (:unknown
             t)))
     :subsumed)
    ;; If the guard is not satisfied, we are subsumed and need to
    ;; post a negated, unreified propagator.
    ((and (odo:assigned-p -guard-var-)
          (if -guard-negated-p-
              (odo:assigned-value -guard-var-)
              (not (odo:assigned-value -guard-var-))))
     (constraint-system/replace-propagator! -constraint-system-
                                            -state-space-
                                            p
                                            (make-propagator-for-predicate -predicate- -constraint-system- -state-space- t)))
    (t
     (ecase (predicate-state -predicate- -constraint-system- -state-space-)
       (:sat
        ;; If the helper is satisfied, we are subsumed and need to make sure the
        ;; guard holds.
        (assert! -guard-var- := (not -guard-negated-p-))
        :subsumed)
       ((:unsat :inactive)
        ;; If the helper cannot be satisfied or is inactive, we are subsumed and
        ;; don't need to do anything else.
        :subsumed)
       (:unknown
        nil)))))

(defun make-propagator/flah-reif (guard predicate guard-negated-p)
  (make-flah-reif :guard-var guard
                  :predicate predicate
                  :guard-negated-p guard-negated-p))

(define-propagator-subscriber ((p flah-reif))
  (subscribe! -constraint-system- -guard-var- p :value)
  (predicate-subscribe! -predicate- p -constraint-system- -state-space-))
