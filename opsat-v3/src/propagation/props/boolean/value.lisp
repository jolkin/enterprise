(uiop:define-package #:opsat-v3/propagation/props/boolean/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:import-from #:odo))

(in-package #:opsat-v3/propagation/props/boolean/value)

(defsection @opsat-v3-dev/propagation/props/boolean/value (:title "Boolean value propagator")
  "placeholder"
  (make-boolean-value-propagator function)
  (make-boolean-or-value-propagator function)
  (make-boolean-and-value-propagator function))

(defun make-boolean-value-propagator (variable negated)
  (assert! variable := (not negated))
  nil)

(define-propagator (boolean-prop
                    (:abstract t))
  (positive nil :type :variable-vector
            :read-only t)
  (negative nil :type :variable-vector
            :read-only t))

(define-propagator-subscriber ((p boolean-prop))
  (iter (for v :in-opsat-v3-xvector -positive-)
        (subscribe! -constraint-system- v p :value)
        (subscribe! -constraint-system- v p :activation))
  (iter (for v :in-opsat-v3-xvector -negative-)
        (subscribe! -constraint-system- v p :value)
        (subscribe! -constraint-system- v p :activation)))

(defun definitely-true-p (var)
  (and (odo:assigned-p var)
       (odo:assigned-value var)))

(defun definitely-false-p (var)
  (and (odo:assigned-p var)
       (not (odo:assigned-value var))))

(defun maybe-true-p (var)
  (and (odo:in-domain-p var t)
       (var-base/active-p var)
       (not (odo:assigned-p var))))

(defun maybe-false-p (var)
  (and (odo:in-domain-p var nil)
       (var-base/active-p var)
       (not (odo:assigned-p var))))



(define-propagator (boolean-or-value (:include boolean-prop)))

(define-propagation-method (boolean-or-value)
    ()
  (cond
    ((xsome #'definitely-true-p
            -positive-)
     :subsumed)
    ((xsome #'definitely-false-p
            -negative-)
     :subsumed)
    (t
     (let* ((num-maybe-true (xcount-if #'maybe-true-p -positive-))
            (num-maybe-false (xcount-if #'maybe-false-p -negative-))
            (sum (+ num-maybe-true num-maybe-false)))
       (when (zerop sum)
         (fail))
       (when (= sum 1)
         (if (= num-maybe-true 1)
             (let ((the-var (xfind-if #'maybe-true-p -positive-)))
               (assert! the-var :active t)
               (assert! the-var := t))
             (let ((the-var (xfind-if #'maybe-false-p -negative-)))
               (assert! the-var :active t)
               (assert! the-var := nil)))
         :subsumed)))))

(define-propagator-split-count (boolean-or-value)
    ()
  ;; Collect all the variables we can use to make this predicate true.
  (+
   (iter (for v :in-opsat-v3-xvector -positive-)
         (when (maybe-true-p v)
           (sum 1)))
   (iter (for v :in-opsat-v3-xvector -negative-)
         (when (maybe-false-p v)
           (sum 1)))))

(define-propagator-split-method (boolean-or-value)
    ()
  "Generate children such that each each variable that could potentially make
this predicate true is set to the appropriate value in exactly one of the
children. This implies that if the first child is `p1 := t`, every subsequent
child *must* have `p1 := nil` asserted as well. This guarnatees the search is
systematic because every split has disjoint children.

However, there's a trick when dealing with conditional variables that we can use
to keep the branching factor down. Let's examine a variable in the positive
list, `p1`. If its activation status is unknown, it can be used to satisfy this
constraint only if it is both assigned true *and* made active: `p1 := t` AND `p1
:active t`. A naive approach to ensure systematicity would require subsequent
variables (say non-conditional p2) to generate TWO children: one with `p1
:active t` and `p1 := nil` and one with `p1 :active nil`. However, we can ensure
subsequent children are disjoint by simply asserting `p1 := nil` and ignoring
the activation status. That is sufficient to ensure disjointedness *and*
completeness (because if a variable is made inactive, it doesn't matter what its
domain is)."
  (let ((previous nil))
    (append
     (iter (for v :in-opsat-v3-xvector -positive-)
           (when (maybe-true-p v)
             (if (eql (var-base/active-p v) :unknown)
                 (if (odo:in-domain-p v nil)
                     (collect (list* `(,v :active t) `(,v := t)
                                     previous))
                     (collect (list* `(,v :active t) previous)))
                 (collect (list* `(,v := t) previous)))
             ;; This is another slight trick for the activation = :unknown
             ;; domain = {t} case. Since this wipes out the domain, it forces
             ;; the variable to go :inactive, keeping the logic in this function
             ;; nice and clear.
             (push `(,v := nil) previous)))
     (iter (for v :in-opsat-v3-xvector -negative-)
           (when (maybe-false-p v)
             (if (eql (var-base/active-p v) :unknown)
                 (if (odo:in-domain-p v t)
                     (collect (list* `(,v :active t) `(,v := nil)
                                     previous))
                     (collect (list* `(,v :active t) previous)))
                 (collect (list* `(,v := nil) previous)))
             (push `(,v := t) previous))))))

(defun make-boolean-or-value-propagator (positive negative)
  (when (and (null positive)
             (null negative))
    (fail))
  (make-boolean-or-value :positive positive
                         :negative negative))



(defun make-boolean-and-value-propagator (positive negative)
  (map nil (lambda (p)
             (assert! p := t))
       positive)
  (map nil (lambda (n)
             (assert! n := nil))
       negative))
