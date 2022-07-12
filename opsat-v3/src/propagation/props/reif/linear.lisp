(uiop:define-package #:opsat-v3/propagation/props/reif/linear
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/linear/all
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:import-from #:odo
                #:max-val
                #:min-val))

(in-package #:opsat-v3/propagation/props/reif/linear)

(defsection @opsat-v3-dev/propagation/props/reif/linear (:title "Linear Reif")
  "placeholder"
  (make-predicate/linear-ge-bounds function)
  (make-predicate/linear-gt-bounds function)
  (make-predicate/linear-le-bounds function)
  (make-predicate/linear-lt-bounds function)
  (make-predicate/linear-eq-bounds function)
  (make-predicate/linear-ne-bounds function))

(define-predicate linear-bounds
  (vars nil :type :variable-vector :read-only t)
  (coeffs nil :type :constant-vector :read-only t)
  (val nil :type :real :read-only t))

(defun %max-possible-value (c v)
  "Given a coefficient and a variable, return the max possible value
that can be achieved by multiplying `C` and `V`."
  (if (plusp c)
      (* c (odo:max-val v))
      (* c (odo:min-val v))))

(defun max-possible-value-single (c v)
  (ecase (var-base/active-p v)
    (t
     (%max-possible-value c v))
    ((nil)
     0)
    (:unknown
     (max 0 (%max-possible-value c v)))))

(defun %min-possible-value (c v)
  "Given a coefficient and a variable, return the minimum possible
value that can be achieved by multiplying `C` and `V`."
  (if (minusp c)
      (* c (odo:max-val v))
      (* c (odo:min-val v))))

(defun min-possible-value-single (c v)
  (ecase (var-base/active-p v)
    (t
     (%min-possible-value c v))
    ((nil)
     0)
    (:unknown
     (min 0 (%min-possible-value c v)))))

(defun max-possible-value (cs vs)
  (iter (for v :in-opsat-v3-xvector vs)
        (for c :in-vector cs)
        (summing (max-possible-value-single c v))))

(defun min-possible-value (cs vs)
  (iter (for v :in-opsat-v3-xvector vs)
        (for c :in-vector cs)
        (summing (min-possible-value-single c v))))

(define-predicate-subscriber ((pred linear-bounds) prop)
  (iter (for v :in-opsat-v3-xvector -vars-)
        (subscribe! -constraint-system- v prop :bound)))



(define-predicate (ge-bounds (:include linear-bounds)))

(define-predicate-state-checker (ge-bounds) ()
  (if (xsome #'var-base/active-p -vars-)
      (let ((min (min-possible-value -coeffs- -vars-))
            (max (max-possible-value -coeffs- -vars-)))
        (cond
          ((>= min -val-)
           :sat)
          ((< max -val-)
           :unsat)
          (t
           :unknown)))
      :inactive))

(define-predicate-propagator-maker ((pred ge-bounds) negated-p) ()
  (if negated-p
      (make-propagator/linear-lt -coeffs- (copy-xvector -vars- :unbox t) -val-)
      (make-propagator/linear-ge -coeffs- (copy-xvector -vars- :unbox t) -val-)))

(defun make-predicate/linear-ge-bounds (coeffs vars val)
  (make-ge-bounds :vars (coerce vars 'vector)
                  :coeffs (coerce coeffs 'vector)
                  :val val))



(define-predicate (gt-bounds (:include linear-bounds)))

(define-predicate-state-checker (gt-bounds) ()
  (if (xsome #'var-base/active-p -vars-)
      (let ((min (min-possible-value -coeffs- -vars-))
            (max (max-possible-value -coeffs- -vars-)))
        (cond
          ((> min -val-)
           :sat)
          ((<= max -val-)
           :unsat)
          (t
           :unknown)))
      :inactive))

(define-predicate-propagator-maker ((pred gt-bounds) negated-p) ()
  (if negated-p
      (make-propagator/linear-le -coeffs- (copy-xvector -vars- :unbox t) -val-)
      (make-propagator/linear-gt -coeffs- (copy-xvector -vars- :unbox t) -val-)))

(defun make-predicate/linear-gt-bounds (coeffs vars val)
  (make-gt-bounds :vars (coerce vars 'vector)
                  :coeffs (coerce coeffs 'vector)
                  :val val))



(define-predicate (le-bounds (:include linear-bounds)))

(define-predicate-state-checker (le-bounds) ()
  (if (xsome #'var-base/active-p -vars-)
      (let ((min (min-possible-value -coeffs- -vars-))
            (max (max-possible-value -coeffs- -vars-)))
        (cond
          ((<= max -val-)
           :sat)
          ((> min -val-)
           :unsat)
          (t
           :unknown)))
      :inactive))

(define-predicate-propagator-maker ((pred le-bounds) negated-p) ()
  (if negated-p
      (make-propagator/linear-gt -coeffs- (copy-xvector -vars- :unbox t) -val-)
      (make-propagator/linear-le -coeffs- (copy-xvector -vars- :unbox t) -val-)))

(defun make-predicate/linear-le-bounds (coeffs vars val)
  (make-le-bounds :vars (coerce vars 'vector)
                  :coeffs (coerce coeffs 'vector)
                  :val val))



(define-predicate (lt-bounds (:include linear-bounds)))

(define-predicate-state-checker (lt-bounds) ()
  (if (xsome #'var-base/active-p -vars-)
      (let ((min (min-possible-value -coeffs- -vars-))
            (max (max-possible-value -coeffs- -vars-)))
        (cond
          ((< max -val-)
           :sat)
          ((>= min -val-)
           :unsat)
          (t
           :unknown)))
      :inactive))

(define-predicate-propagator-maker ((pred lt-bounds) negated-p) ()
  (if negated-p
      (make-propagator/linear-ge -coeffs- (copy-xvector -vars- :unbox t) -val-)
      (make-propagator/linear-lt -coeffs- (copy-xvector -vars- :unbox t) -val-)))

(defun make-predicate/linear-lt-bounds (coeffs vars val)
  (make-lt-bounds :vars (coerce vars 'vector)
                  :coeffs (coerce coeffs 'vector)
                  :val val))



(define-predicate (eq-bounds (:include linear-bounds)))

(define-predicate-state-checker (eq-bounds) ()
  (if (xsome #'var-base/active-p -vars-)
      (let ((min (min-possible-value -coeffs- -vars-))
            (max (max-possible-value -coeffs- -vars-)))
        (cond
          ((> min -val-)
           :unsat)
          ((< max -val-)
           :unsat)
          ((and (= min -val-)
                (= max -val-))
           :sat)
          (t
           :unknown)))
      :inactive))

(define-predicate-propagator-maker ((pred eq-bounds) negated-p) ()
  (if negated-p
      (make-propagator/linear-ne -coeffs- (copy-xvector -vars- :unbox t) -val-)
      (make-propagator/linear-eq -coeffs- (copy-xvector -vars- :unbox t) -val-)))

(defun make-predicate/linear-eq-bounds (coeffs vars val)
  (make-eq-bounds :vars (coerce vars 'vector)
                  :coeffs (coerce coeffs 'vector)
                  :val val))



(define-predicate (ne-bounds (:include linear-bounds)))

(define-predicate-state-checker (ne-bounds) ()
  (if (xsome #'var-base/active-p -vars-)
      (let ((min (min-possible-value -coeffs- -vars-))
            (max (max-possible-value -coeffs- -vars-)))
        (cond
          ((> min -val-)
           :sat)
          ((< max -val-)
           :sat)
          ((and (= min -val-)
                (= max -val-))
           :unsat)
          (t
           :unknown)))
      :inactive))

(define-predicate-propagator-maker ((pred ne-bounds) negated-p) ()
  (if negated-p
      (make-propagator/linear-eq -coeffs- (copy-xvector -vars- :unbox t) -val-)
      (make-propagator/linear-ne -coeffs- (copy-xvector -vars- :unbox t) -val-)))

(defun make-predicate/linear-ne-bounds (coeffs vars val)
  (make-ne-bounds :vars (coerce vars 'vector)
                  :coeffs (coerce coeffs 'vector)
                  :val val))
