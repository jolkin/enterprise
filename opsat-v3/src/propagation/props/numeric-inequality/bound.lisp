(uiop:define-package #:opsat-v3/propagation/props/numeric-inequality/bound
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo))

(in-package :opsat-v3/propagation/props/numeric-inequality/bound)

(defsection @opsat-v3-dev/propagation/props/numeric-inequality/bound
    (:title "Numeric inequality propagators")
  (make-lt-propagator/bound function)
  (make-le-propagator/bound function))



(define-propagator lt-bound
  (left nil :type :variable
        :read-only t)
  (right nil :type :variable
         :read-only t))

(define-propagation-method (lt-bound)
    ()
  (when (eql (var-base/active-p -right-) t)
    (assert! -left- :< (odo:max-val -right-)))
  (when (eql (var-base/active-p -left-) t)
    (assert! -right- :> (odo:min-val -left-)))
  (when (> (odo:min-val -right-)
           (odo:max-val -left-))
    :subsumed))

(defun make-lt-propagator/bound (left right)
  (cond
    ((not (var-base-p right))
     (assert! left :< right)
     nil)
    ((not (var-base-p left))
     (assert! right :> left)
     nil)
    (t
     (make-lt-bound :left left
                    :right right))))

(define-propagator-subscriber ((p lt-bound))
  (subscribe! -constraint-system- -left- p :bound)
  (subscribe! -constraint-system- -right- p :bound))



(define-propagator le-bound
  (left nil :type :variable
        :read-only t)
  (right nil :type :variable
         :read-only t))

(define-propagation-method (le-bound)
    ()
  (when (eql (var-base/active-p -right-) t)
    (assert! -left- :<= (odo:max-val -right-)))
  (when (eql (var-base/active-p -left-) t)
    (assert! -right- :>= (odo:min-val -left-)))
  (when (>= (odo:min-val -right-)
            (odo:max-val -left-))
    :subsumed))

(defun make-le-propagator/bound (left right)
  (cond
    ((and (not (var-base-p right))
          (not (var-base-p left)))
     (assert (<= left right)))
    ((not (var-base-p right))
     (assert! left :<= right)
     nil)
    ((not (var-base-p left))
     (assert! right :>= left)
     nil)
    (t
     (make-le-bound :left left
                    :right right))))

(define-propagator-subscriber ((p le-bound))
  (subscribe! -constraint-system- -left- p :bound)
  (subscribe! -constraint-system- -right- p :bound))
