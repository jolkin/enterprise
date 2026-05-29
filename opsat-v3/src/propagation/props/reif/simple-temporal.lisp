(uiop:define-package #:opsat-v3/propagation/props/reif/simple-temporal
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:import-from #:odo
                #:max-val
                #:min-val))

(in-package #:opsat-v3/propagation/props/reif/simple-temporal)

(defsection @opsat-v3-dev/propagation/props/reif/simple-temporal (:title "Simple Temporal Reif")
  "placeholder"
  (make-predicate/simple-temporal function))

(define-predicate simple-temporal
  (from-event nil :type :variable :read-only t)
  (to-event nil :type :variable :read-only t)
  (lower-bound nil :type :real :read-only t)
  (upper-bound nil :type :real :read-only t))

(defun %max-possible-value (c v)
  "Given a coefficient and a variable, return the max possible value
that can be achieved by multiplying `C` and `V`."
  (if (plusp c)
      (* c (odo:max-val v))
      (* c (odo:min-val v))))

(defun %min-possible-value (c v)
  "Given a coefficient and a variable, return the minimum possible
value that can be achieved by multiplying `C` and `V`."
  (if (minusp c)
      (* c (odo:max-val v))
      (* c (odo:min-val v))))

(defun max-possible-value (cs vs)
  (iter (for v :in-vector vs)
        (for c :in-vector cs)
        (summing (%max-possible-value c v))))

(defun min-possible-value (cs vs)
  (iter (for v :in-vector vs)
        (for c :in-vector cs)
        (summing (%min-possible-value c v))))

(define-predicate-subscriber ((pred simple-temporal) prop)
  (subscribe! -constraint-system- -from-event- prop :bound)
  (subscribe! -constraint-system- -to-event- prop :bound))

(define-predicate-state-checker (simple-temporal) ()
  (if (and (var-base/active-p -from-event-)
           (var-base/active-p -to-event-))
      (let* ((variable-vector (make-array 2 :initial-contents (list -from-event- -to-event-)))
             (coeff-vector #(-1 1))
             (max-value (max-possible-value coeff-vector variable-vector))
             (min-value (min-possible-value coeff-vector variable-vector))
             (lb -lower-bound-)
             (ub -upper-bound-))
        (let ((out
                (cond
                  ((< ub min-value)
                   :unsat)
                  ((> lb max-value)
                   :unsat)
                  ((and (> min-value lb)
                        (< max-value ub))
                   :sat)
                  (t
                   :unknown))))
          out))
      :inactive))

(define-predicate-propagator-maker ((pred simple-temporal) negated-p) ()
  (assert (not negated-p))
  ;; TODO: Make triple sure that this is used only when ITC is in use.
  nil)

(defun make-predicate/simple-temporal (from-event to-event lower-bound upper-bound)
  (make-simple-temporal :from-event from-event
                        :to-event to-event
                        :lower-bound (if (eql lower-bound odo:+-infinity+)
                                         most-negative-fixnum
                                         lower-bound)
                        :upper-bound (if (eql upper-bound odo:+infinity+)
                                         most-positive-fixnum
                                         upper-bound)))
