(uiop:define-package #:opsat-v3/propagation/props/equality/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo))

(in-package :opsat-v3/propagation/props/equality/value)

(defsection @opsat-v3-dev/propagation/props/equality/value (:title "Equality propagator")
  (make-equality-propagator/value function))



(define-propagator equality-value
  (left nil :type :variable :read-only t)
  (right nil :type :variable :read-only t))

(define-propagator computed-equality-value
    (left nil :type :variable :read-only t)
  (right nil :type :function :read-only t))

(define-propagation-method (computed-equality-value) ()
  (cond
    (when (every #'odo:assigned-p (odo:scope -right-))
      (assert! -left- := (odo:eval-expression -right-)))))

(define-propagation-method (equality-value) ()
  (cond
    ((odo:assigned-p -left-)
     (assert! -right- := (odo:assigned-value -left-))
     :subsumed)
    ((odo:assigned-p -right-)
     (assert! -left- := (odo:assigned-value -right-))
     :subsumed)))

(defun make-equality-propagator/value (left right)
  ;;(break "check propagator")
  (if (not (var-base-p right))
      (progn
        (assert! left := right)
        nil)
      (make-equality-value :left left
                           :right right)))

(define-propagator-subscriber ((p computed-equality-value))
  (dolist (v (odo:scope -right-))
    (when (var-base-p v)
      (subscribe! -constraint-system v p :value)
      (subscribe! -constraint-system- v p :activation))))

(define-propagator-subscriber ((p equality-value))
  (subscribe! -constraint-system- -left- p :value)
  (subscribe! -constraint-system- -left- p :activation)
  (subscribe! -constraint-system- -right- p :value)
  (subscribe! -constraint-system- -right- p :activation))
