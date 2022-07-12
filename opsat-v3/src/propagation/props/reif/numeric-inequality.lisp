(uiop:define-package #:opsat-v3/propagation/props/reif/numeric-inequality
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/numeric-inequality/all
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:import-from #:odo
                #:max-val
                #:min-val))

(in-package #:opsat-v3/propagation/props/reif/numeric-inequality)

(defsection @opsat-v3-dev/propagation/props/reif/numeric-inequality
    (:title "Numeric inequality Reif")
  "placeholder"
  (make-predicate/lt-bounds function)
  (make-predicate/le-bounds function))

(define-predicate lt-bounds
  (left nil :type :variable-or-constant :read-only t)
  (right nil :type :variable-or-constant :read-only t))

(define-predicate-state-checker (lt-bounds) ()
  (let (left-lb
        left-ub
        right-lb
        right-ub)

    (if (var-base-p -left-)
        (progn
          (setf left-lb (odo:min-val -left-))
          (setf left-ub (odo:max-val -left-)))
        (progn
          (setf left-lb -left-)
          (setf left-ub -left-)))

    (if (var-base-p -right-)
        (progn
          (setf right-lb (odo:min-val -right-))
          (setf right-ub (odo:max-val -right-)))
        (progn
          (setf right-lb -right-)
          (setf right-ub -right-)))
    (cond
      ((or (not (safe-var-base/active-p -left-))
           (not (safe-var-base/active-p -right-)))
       :inactive)
      ((< left-ub right-lb)
       :sat)
      ((>= left-lb right-ub)
       :unsat)
      (t
       :unknown))))

(define-predicate-subscriber ((pred lt-bounds) prop)
  (when (var-base-p -left-)
    (subscribe! -constraint-system- -left- prop :bound))
  (when (var-base-p -right-)
    (subscribe! -constraint-system- -right- prop :bound)))

(define-predicate-propagator-maker ((pred lt-bounds) negated-p) ()
  (if negated-p
      (make-propagator/le -right- -left-)
      (make-propagator/lt -left- -right-)))

(defun make-predicate/lt-bounds (left right)
  (make-lt-bounds :left left
                  :right right))


(define-predicate le-bounds
  (left nil :type :variable-or-constant :read-only t)
  (right nil :type :variable-or-constant :read-only t))

(define-predicate-state-checker (le-bounds) ()
  (let (left-lb
        left-ub
        right-lb
        right-ub)

    (if (var-base-p -left-)
        (progn
          (setf left-lb (odo:min-val -left-))
          (setf left-ub (odo:max-val -left-)))
        (progn
          (setf left-lb -left-)
          (setf left-ub -left-)))

    (if (var-base-p -right-)
        (progn
          (setf right-lb (odo:min-val -right-))
          (setf right-ub (odo:max-val -right-)))
        (progn
          (setf right-lb -right-)
          (setf right-ub -right-)))
    (cond
      ((<= left-ub right-lb)
       :sat)
      ((> left-lb right-ub)
       :unsat)
      (t
       :unknown))))

(define-predicate-subscriber ((pred le-bounds) prop)
  (when (var-base-p -left-)
    (subscribe! -constraint-system- -left- prop :bound))
  (when (var-base-p -right-)
    (subscribe! -constraint-system- -right- prop :bound)))

(define-predicate-propagator-maker ((pred le-bounds) negated-p) ()
  (if negated-p
      (make-propagator/lt -right- -left-)
      (make-propagator/le -left- -right-)))

(defun make-predicate/le-bounds (left right)
  (make-le-bounds :left left
                  :right right))
