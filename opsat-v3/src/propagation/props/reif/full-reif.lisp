(uiop:define-package #:opsat-v3/propagation/props/reif/full-reif
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo
                #:assigned-p
                #:assigned-value
                #:variable-activation-status))

(in-package #:opsat-v3/propagation/props/reif/full-reif)

(defsection @opsat-v3-dev/propagation/props/reif/full-reif (:title "Full Reif")
  "placeholder"
  (make-propagator/full-reif function))

(define-propagator full-reif
  (guard-var nil :type :variable)
  (predicate nil :type :predicate)
  (guard-negated-p nil :type :boolean :read-only t))

(define-propagation-method ((p full-reif))
    ()
  (cond
    ;; if the guard is inactive, we are subsumed.
    ((eql (variable-activation-status -guard-var-) :inactive)
    ;; (break "INACTIVE")
     :subsumed)
    ;; if the guard is satisfied, we are subsumed and need to post an
    ;; unreified propagator.
    ((and (odo:assigned-p -guard-var-)
          (if -guard-negated-p-
              (not (odo:assigned-value -guard-var-))
              (odo:assigned-value -guard-var-)))
  ;;   (break "REPLACE")
     (constraint-system/replace-propagator! -constraint-system-
                                            -state-space-
                                            p
                                            (make-propagator-for-predicate -predicate- -constraint-system- -state-space- nil)))
    ;; If the guard is not satisfied, we are subsumed and need to post
    ;; a negated, unreified propagator
    ((and (odo:assigned-p -guard-var-)
          (if -guard-negated-p-
              (odo:assigned-value -guard-var-)
              (not (odo:assigned-value -guard-var-))))
;;     (break "REPLACE 2")
     (constraint-system/replace-propagator! -constraint-system-
                                            -state-space-
                                            p
                                            (make-propagator-for-predicate -predicate- -constraint-system- -state-space- t)))
    ;; If the guard is inactive, we are subsumed.
    (t
     ;;(break "huh")
     (ecase (predicate-state -predicate- -constraint-system- -state-space-)
       (:sat
        ;; If the helper is satisfied, we are subsumed and need to
        ;; make sure the guard holds as well.
        (assert! -guard-var- := (not -guard-negated-p-))
        :subsumed)
       (:unsat
        ;; If the helper cannot be satisfied, we are subsumed and need
        ;; to make sure the guard is false.
        (assert! -guard-var- := -guard-negated-p-)
        :subsumed)
       (:inactive
        :subsumed)
       (:unknown
        nil)))))

(defun make-propagator/full-reif (guard predicate guard-negated-p)
  (make-full-reif :guard-var guard
                  :predicate predicate
                  :guard-negated-p guard-negated-p))

(define-propagator-subscriber ((p full-reif))
  (subscribe! -constraint-system- -guard-var- p :value)
  (predicate-subscribe! -predicate- p -constraint-system- -state-space-))
