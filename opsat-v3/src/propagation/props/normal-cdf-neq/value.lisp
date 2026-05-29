(uiop:define-package #:opsat-v3/propagation/props/normal-cdf-neq/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/utils/normal
          #:alexandria
          #:anaphora)
  (:import-from #:odo))

(in-package #:opsat-v3/propagation/props/normal-cdf-neq/value)

(defsection @opsat-v3-dev/propagation/props/normal-cdf-neq/value (:title "Normal-Neq value propagator")
  (make-normal-cdf-neq-value-propagator function))

;;; Propagator

(define-propagator normal-cdf-neq-value
  (mu nil :type :real)
  (sigma nil :type :real)
  (var nil :type :variable)
  (right nil :type :variable))

(define-propagation-method (normal-cdf-neq-value)
    ()
  (cond
    ((odo:assigned-p -var-)
     (assert! -right- :/= (gaussian-cdf (odo:assigned-value -var-) -mu- -sigma-))
     :subsumed)
    ((odo:assigned-p -right-)
     (assert! -var- :/= (inverse-normal-cdf (odo:assigned-value -right-) -mu- -sigma-))
     :subsumed)))

(defun make-normal-cdf-neq-value-propagator (mu sigma var right)
  (unless (and (or (not (var-base-p mu))
                   (eql (var-base/active-p mu) t))
               (or (not (var-base-p sigma))
                   (eql (var-base/active-p sigma) t))
               (or (not (var-base-p var))
                   (eql (var-base/active-p var) t))
               (or (not (var-base-p right))
                   (eql (var-base/active-p right) t)))
    (error "normal-cdf-eq/value can't handle conditional variables"))
  (make-normal-cdf-neq-value :mu mu
                             :sigma sigma
                             :var var
                             :right right))

(define-propagator-subscriber ((p normal-cdf-neq-value))
  (subscribe! -constraint-system- -var- p :value)
  (subscribe! -constraint-system- -right- p :value))

;;; ========================== Helper functions ===========================
;; binary search for inverse normal because no one decided to implement it
;; with a licence that was acceptable to us - might be slow
(defun inverse-normal-cdf (quantile mu sigma &key (epsilon 1d-15))

  (let ((target (coerce quantile 'double-float))
        (upper (+ (coerce mu 'double-float) (* 20 (coerce sigma 'double-float))))
        (lower (- (coerce mu 'double-float) (* 20 (coerce sigma 'double-float))))
        (guess mu)
        (guess-q .5))
    (loop until (< (abs (- guess-q target)) epsilon) do
         (if (< guess-q quantile)
             (setf lower guess)
             (setf upper guess))
         (setf guess (+ lower (/ (- upper lower) 2)))
         (setf guess-q (gaussian-cdf guess mu sigma)))
    guess))
