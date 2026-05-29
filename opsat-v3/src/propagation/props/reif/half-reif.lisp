(uiop:define-package #:opsat-v3/propagation/props/reif/half-reif
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo
                #:assigned-p
                #:assigned-value
                #:variable-activation-status))

(in-package #:opsat-v3/propagation/props/reif/half-reif)

(defsection @opsat-v3-dev/propagation/props/reif/half-reif (:title "Half Reif")
  "placeholder"
  (make-propagator/half-reif function))

(define-propagator half-reif
  (guard-var nil :type :variable :read-only t)
  (predicate nil :type :predicate :read-only t)
  (guard-negated-p nil :type :boolean :read-only t))

(define-propagation-method ((p half-reif)) ()
  (cond
    ;; if the guard is satisfied, we are subsumed and need to post an
    ;; unreified propagator.
    ((and (odo:assigned-p -guard-var-)
          (eql (variable-activation-status -guard-var-) :active)
          (if -guard-negated-p-
              (not (odo:assigned-value -guard-var-))
              (odo:assigned-value -guard-var-)))
     (constraint-system/replace-propagator! -constraint-system-
                                            -state-space-
                                            p
                                            (make-propagator-for-predicate -predicate- -constraint-system- -state-space- nil)))
    ;; If the guard is not satisfied or is inactive, we are subsumed and don't
    ;; need to do anything else.
    ((and (odo:assigned-p -guard-var-)
          (ecase (odo:assigned-value -guard-var-)
            (t
             -guard-negated-p-)
            ((nil)
             (not -guard-negated-p-))
            (:unknown
             t)))
     :subsumed)
    (t
     (let ((pred-state (predicate-state -predicate- -constraint-system- -state-space-)))
       (ecase pred-state
         ((:sat :inactive)
          ;; If the helper is satisfied or inactive, we are subsumed and don't
          ;; need to do anything.
          :subsumed)
         (:unsat
          ;; If the helper cannot be satisfied, we are subsumed and need
          ;; to make sure the guard is false.
          (assert! -guard-var- := -guard-negated-p-)
          :subsumed)
         (:unknown
          ;; Can't do anything.
          nil))))))

(defun make-propagator/half-reif (guard predicate guard-negated-p)
  (make-half-reif :guard-var guard
                  :predicate predicate
                  :guard-negated-p guard-negated-p))

(define-propagator-subscriber ((p half-reif))
  (subscribe! -constraint-system- -guard-var- p :value)
  (predicate-subscribe! -predicate- p -constraint-system- -state-space-))
