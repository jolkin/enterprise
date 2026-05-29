(uiop:define-package #:opsat-v3/propagation/props/reif/equality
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
                #:boolean-domain-p
                #:in-domain-p
                #:min-val
                #:max-val))

(in-package #:opsat-v3/propagation/props/reif/equality)

(defsection @opsat-v3-dev/propagation/props/reif/equality (:title "Equality Reif")
  "placeholder"
  (make-predicate/equality function)
  (reif-test-eq/bound function))

(define-predicate equality-pred
  (left nil :type :variable :read-only t)
  (right nil :type :variable-or-constant :read-only t))

(defun make-predicate/equality (left right)
  (make-equality-pred :left left
                      :right right))

(defun reif-test-eq/bound (left right)
  (cond
    ((or (not (safe-var-base/active-p left))
         (not (safe-var-base/active-p right)))
     :inactive)
    ((and (var-base-p right)
          (odo:boolean-domain-p right t))
     (if (and (odo:assigned-p left)
              (odo:assigned-p right))
         (if (eql (odo:assigned-value left) (odo:assigned-value right))
             :sat
             :unsat)
         :unknown))
    ((odo:boolean-domain-p left t)
     (if (odo:assigned-p left)
         (if (eql (odo:assigned-value left) right)
             :sat
             :unsat)
         :unknown))
    ((var-base-p right)
     (multiple-value-bind (left-min left-min-closed-p) (odo:min-val left)
       (multiple-value-bind (left-max left-max-closed-p) (odo:max-val left)
         (multiple-value-bind (right-min right-min-closed-p) (odo:min-val right)
           (multiple-value-bind (right-max right-max-closed-p) (odo:max-val right)
             (cond
               ((and (= left-min left-max)
                     (= right-min right-max))
                (if (= left-min right-min)
                    :sat
                    :unsat))
               ((> left-min right-max)
                :unsat)
               ((> right-min left-max)
                :unsat)
               ((< left-max right-min)
                :unsat)
               ((< right-max left-min)
                :unsat)
               ((and (= left-min right-max)
                     (not (and left-min-closed-p
                               right-max-closed-p)))
                :unsat)
               ((and (= right-min left-max)
                     (not (and left-max-closed-p
                               right-min-closed-p)))
                :unsat)
               (t
                :unknown)))))))
    (t
     (multiple-value-bind (left-min left-min-closed-p) (odo:min-val left)
       (multiple-value-bind (left-max left-max-closed-p) (odo:max-val left)
         (cond
           ((and (= left-max left-min))
            (if (= left-min right)
                :sat
                :unsat))
           ((< right left-min)
            :unsat)
           ((> right left-max)
            :unsat)
           ((and (= right left-min)
                 (not left-min-closed-p))
            :unsat)
           ((and (= right left-max)
                 (not left-max-closed-p))
            :unsat)
           (t
            :unknown)))))))

(define-predicate-state-checker (equality-pred) ()
  (reif-test-eq/bound -left- -right-))

(define-predicate-propagator-maker ((pred equality-pred) negated-p) ()
  (if negated-p
      (make-propagator/inequality -left-
                                  -right-)
      (make-propagator/equality -left-
                                -right-)))

(define-predicate-subscriber ((pred equality-pred) prop)
  (subscribe! -constraint-system- -left- prop :bound)
  (when (var-base-p -right-)
    (subscribe! -constraint-system- -right- prop :bound)))
