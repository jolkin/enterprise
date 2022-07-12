(uiop:define-package #:opsat-v3/propagation/props/reif/inequality
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/equality/all
          #:opsat-v3/propagation/props/inequality/all
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo
                #:assigned-p
                #:assigned-value
                #:in-domain-p
                #:min-val
                #:max-val))

(in-package #:opsat-v3/propagation/props/reif/inequality)

(defsection @opsat-v3-dev/propagation/props/reif/inequality (:title "Inequality Reif")
  "placeholder"
  (make-predicate/inequality function))

(define-predicate inequality-pred
  (left nil :type :variable :read-only t)
  (right nil :type :variable-or-constant :read-only t))

(defun make-predicate/inequality (left right)
  (make-inequality-pred :left left
                        :right right))

(defun reif-test-ieq/bound (left right)
  (cond
    ((or (not (safe-var-base/active-p left))
         (not (safe-var-base/active-p right)))
     :inactive)
    ((var-base-p right)
     (multiple-value-bind (left-min left-min-closed-p) (odo:min-val left)
       (multiple-value-bind (left-max left-max-closed-p) (odo:max-val left)
         (multiple-value-bind (right-min right-min-closed-p) (odo:min-val right)
           (multiple-value-bind (right-max right-max-closed-p) (odo:max-val right)
             (cond
               ((and (= left-min left-max)
                     (= right-min right-max))
                (if (= left-min right-min)
                    :unsat
                    :sat))
               ((> left-min right-max)
                :sat)
               ((> right-min left-max)
                :sat)
               ((< left-max right-min)
                :sat)
               ((< right-max left-min)
                :sat)
               ((and (= left-min right-max)
                     (not (and left-min-closed-p
                               right-max-closed-p)))
                :sat)
               ((and (= right-min left-max)
                     (not (and left-max-closed-p
                               right-min-closed-p)))
                :sat)
               (t
                :unknown)))))))
    (t
     (multiple-value-bind (left-min left-min-closed-p) (odo:min-val left)
       (multiple-value-bind (left-max left-max-closed-p) (odo:max-val left)
         (cond
           ((and (= left-max left-min))
            (if (= left-min right)
                :unsat
                :sat))
           ((< right left-min)
            :sat)
           ((> right left-max)
            :sat)
           ((and (= right left-min)
                 (not left-min-closed-p))
            :sat)
           ((and (= right left-max)
                 (not left-max-closed-p))
            :sat)
           (t
            :unknown)))))))

(define-predicate-state-checker (inequality-pred) ()
  (reif-test-ieq/bound -left- -right-))

(define-predicate-propagator-maker ((pred inequality-pred) negated-p)
    ()
  (if negated-p
      (make-propagator/equality -left- -right-)
      (make-propagator/inequality -left- -right-)))

(define-predicate-subscriber ((pred inequality-pred) prop)
  (subscribe! -constraint-system- -left- prop :bound)
  (when (var-base-p -right-)
    (subscribe! -constraint-system- -right- prop :bound)))
