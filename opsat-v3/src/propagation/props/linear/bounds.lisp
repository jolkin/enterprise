(uiop:define-package #:opsat-v3/propagation/props/linear/bounds
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:anaphora
          #:iterate)
  (:import-from #:odo))

(in-package #:opsat-v3/propagation/props/linear/bounds)

(defsection @opsat-v3-dev/propagation/props/linear/bounds (:title "Linear bounds propagator")
  (make-ge-bounds-propagator function)
  (make-gt-bounds-propagator function)
  (make-le-bounds-propagator function)
  (make-lt-bounds-propagator function)
  (make-eq-bounds-propagator function)
  (make-ne-bounds-propagator function))

(define-propagator (linear-bounds
                    (:abstract t))
  (vars nil :type :variable-vector
        :read-only t)
  (coeffs nil :type :constant-vector
          :read-only t)
  (val nil :type :real
       :read-only t))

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

(define-propagator-subscriber ((p linear-bounds))
  (iter (for v :in-opsat-v3-xvector -vars-)
        (subscribe! -constraint-system- v p :bound)))



(define-propagator (ge-bounds (:include linear-bounds)))

(define-propagation-method (ge-bounds)
    ()
  ;; First, see if this is achievable.
  (let ((max (max-possible-value -coeffs- -vars-)))
    (when (< max -val-)
      (fail))
    (let ((min
           (iter (for v :in-opsat-v3-xvector -vars-)
                 (for c :in-vector -coeffs-)
                 (assert! v (if (plusp c)
                                :>=
                                :<=)
                          (/ (- -val-
                                (- max (max-possible-value-single c v)))
                             c))
                 (summing (min-possible-value-single c v)))))
      (when (>= min -val-)
        :subsumed))))

(defun make-ge-bounds-propagator (coeffs vars val)
  (make-ge-bounds :vars vars
                  :coeffs (copy-seq coeffs)
                  :val val))

(defmethod propagator/describe ((p ge-bounds))
  (let ((lhs (butlast (loop :for coeff :across (%linear-bounds/coeffs p)
                         :for var-index :across (%linear-bounds/vars p)
                         :appending (list (format nil "~A * " coeff)
                                          (list :var var-index)
                                          " + ")))))
    `(,@lhs " >= " ,(format nil "~A" (%linear-bounds/val p)))))



(define-propagator (gt-bounds (:include linear-bounds)))

(define-propagation-method (gt-bounds)
    ()
  ;; First, see if this is achievable.
  (let ((max (max-possible-value -coeffs- -vars-)))
    (when (<= max -val-)
      (fail))
    (let ((min
           (iter (for v :in-opsat-v3-xvector -vars-)
                 (for c :in-vector -coeffs-)
                 (assert! v (if (plusp c)
                                :>
                                :<)
                          (/ (- -val-
                                (- max (max-possible-value-single c v)))
                             c))
                 (summing (min-possible-value-single c v)))))
      (when (> min -val-)
        :subsumed))))

(defun make-gt-bounds-propagator (coeffs vars val)
  (make-gt-bounds :vars vars
                  :coeffs (copy-seq coeffs)
                  :val val))

(defmethod propagator/describe ((p gt-bounds))
  (let ((lhs (butlast (loop :for coeff :across (%linear-bounds/coeffs p)
                         :for var-index :across (%linear-bounds/vars p)
                         :appending (list (format nil "~A * " coeff)
                                          (list :var var-index)
                                          " + ")))))
    `(,@lhs " > " ,(format nil "~A" (%linear-bounds/val p)))))



(defparameter *epsilon* 1d-5)

(define-propagator (le-bounds (:include linear-bounds)))

(define-propagation-method (le-bounds)
    ()
  ;; First, see if this is achievable.
  (let ((min (min-possible-value -coeffs- -vars-)))
    (when (> min (+ -val- *epsilon*))
      (fail))
    (let ((max
           (iter (for v :in-opsat-v3-xvector -vars-)
                 (for c :in-vector -coeffs-)
                 (assert! v (if (plusp c)
                                :<=
                                :>=)
                          (/ (- (+ -val- *epsilon*)
                                (- min (min-possible-value-single c v)))
                             c))
                 (summing (max-possible-value-single c v)))))
      (when (<= max (+ -val- *epsilon*))
        :subsumed))))

(defun make-le-bounds-propagator (coeffs vars val)
  (make-le-bounds :vars vars
                  :coeffs (copy-seq coeffs)
                  :val val))

(defmethod propagator/describe ((p le-bounds))
  (let ((lhs (butlast (loop :for coeff :across (%linear-bounds/coeffs p)
                         :for var-index :across (%linear-bounds/vars p)
                         :appending (list (format nil "~A * " coeff)
                                          (list :var var-index)
                                          " + ")))))
    `(,@lhs " <= " ,(format nil "~A" (%linear-bounds/val p)))))



(define-propagator (lt-bounds (:include linear-bounds)))

(define-propagation-method (lt-bounds)
    ()
  ;; First, see if this is achievable.
  (let ((min (min-possible-value -coeffs- -vars-)))
    (when (>= min -val-)
      (fail))
    (let ((max
           (iter (for v :in-opsat-v3-xvector -vars-)
                 (for c :in-vector -coeffs-)
                 (assert! v (if (plusp c)
                                :<
                                :>)
                          (/ (- -val-
                                (- min (min-possible-value-single c v)))
                             c))
                 (summing (max-possible-value-single c v)))))
      (when (< max -val-)
        :subsumed))))

(defun make-lt-bounds-propagator (coeffs vars val)
  (make-lt-bounds :vars vars
                  :coeffs (copy-seq coeffs)
                  :val val))

(defmethod propagator/describe ((p lt-bounds))
  (let ((lhs (butlast (loop :for coeff :across (%linear-bounds/coeffs p)
                         :for var-index :across (%linear-bounds/vars p)
                         :appending (list (format nil "~A * " coeff)
                                          (list :var var-index)
                                          " + ")))))
    `(,@lhs " < " ,(format nil "~A" (%linear-bounds/val p)))))



(define-propagator (eq-bounds (:include linear-bounds)))

(define-propagation-method (eq-bounds)
    ()
  ;; EQ is essentially an AND of the ge and le propagators.
  ;; First, see if this is achievable.
  (let ((max (max-possible-value -coeffs- -vars-)))
    (when (< max -val-)
      (fail))
    (iter (for v :in-opsat-v3-xvector -vars-)
          (for c :in-vector -coeffs-)
          (assert! v
                   (if (plusp c)
                       :>=
                       :<=)
                   (/ (- -val-
                         (- max (max-possible-value-single c v)))
                      c))))
  ;; First, see if this is achievable.
  (let ((min (min-possible-value -coeffs- -vars-)))
    (when (> min -val-)
      (fail))
    (let ((max
           (iter (for v :in-opsat-v3-xvector -vars-)
                 (for c :in-vector -coeffs-)
                 (assert! v
                          (if (plusp c)
                              :<=
                              :>=)
                          (/ (- -val-
                                (- min (min-possible-value-single c v)))
                             c))
                 (summing (max-possible-value-single c v)))))
      (when (and
             (= min -val-)
             (= max -val-))
        :subsumed))))

(defun make-eq-bounds-propagator (coeffs vars val)
  (make-eq-bounds :vars vars
                  :coeffs (copy-seq coeffs)
                  :val val))

(defmethod propagator/describe ((p eq-bounds))
  (let ((lhs (butlast (loop :for coeff :across (%linear-bounds/coeffs p)
                         :for var-index :across (%linear-bounds/vars p)
                         :appending (list (format nil "~A * " coeff)
                                          (list :var var-index)
                                          " + ")))))
    `(,@lhs " = " ,(format nil "~A" (%linear-bounds/val p)))))



(define-propagator (ne-bounds (:include linear-bounds)))

(define-propagation-method ((p ne-bounds))
    ()
  ;; NE is essentially an OR of the gt and lt propagators.

  ;; First, calculate the minimum and maximum values.
  (let ((max (max-possible-value -coeffs- -vars-))
        (min (min-possible-value -coeffs- -vars-)))
    (cond
      ((and (= max -val-)
            (= min -val-))
       (fail))
      ((= max -val-)
       ;; we know that we can't ever be greater than -val-, so we
       ;; *must* be less than. Replace this propagator with a less
       ;; than propagator.
       (constraint-system/replace-propagator! -constraint-system-
                                              -state-space- p
                                              (make-lt-bounds-propagator -coeffs-
                                                                         (copy-xvector -vars- :unbox t)
                                                                         -val-)))
      ((= min -val-)
       ;; We know that we can't ever be less than -val-, so we *must*
       ;; be greater than. Replace this propagator with a greater than
       ;; propagator.
       (constraint-system/replace-propagator! -constraint-system-
                                              -state-space-
                                              p
                                              (make-gt-bounds-propagator -coeffs-
                                                                         (copy-xvector -vars- :unbox t)
                                                                         -val-)))
      ((< max -val-)
       :subsumed)
      ((> min -val-)
       :subsumed))))

(defun make-ne-bounds-propagator (coeffs vars val)
  (make-ne-bounds :vars vars
                  :coeffs (copy-seq coeffs)
                  :val val))

(defmethod propagator/describe ((p ne-bounds))
  (let ((lhs (butlast (loop :for coeff :across (%linear-bounds/coeffs p)
                         :for var-index :across (%linear-bounds/vars p)
                         :appending (list (format nil "~A * " coeff)
                                          (list :var var-index)
                                          " + ")))))
    `(,@lhs " /= " ,(format nil "~A" (%linear-bounds/val p)))))
