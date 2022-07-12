(uiop:define-package #:opsat-v3/propagation/props/inequality/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo))

(in-package :opsat-v3/propagation/props/inequality/value)

(defsection @opsat-v3-dev/propagation/props/inequality/value (:title "Inequality propagator")
  (make-inequality-propagator/value function))



(define-propagator inequality-value
  (left nil :type :variable
        :read-only t)
  (right nil :type :variable
         :read-only t))

(define-propagation-method (inequality-value)
    ()
  (cond
    ((odo:assigned-p -left-)
     (assert! -right- :/= (odo:assigned-value -left-))
     :subsumed)
    ((odo:assigned-p -right-)
     (assert! -left- :/= (odo:assigned-value -right-))
     :subsumed)))

(defun make-inequality-propagator/value (left right)
  (if (not (var-base-p right))
      (progn
        (assert! left :/= right)
        nil)
      (make-inequality-value :left left
                             :right right)))

(define-propagator-subscriber ((p inequality-value))
  (subscribe! -constraint-system- -left- p :value)
  (subscribe! -constraint-system- -left- p :activation)
  (subscribe! -constraint-system- -right- p :value)
  (subscribe! -constraint-system- -right- p :activation))
