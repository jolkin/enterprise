(uiop:define-package #:opsat-v3/propagation/props/numeric-inequality/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/numeric-inequality/bound))

(in-package #:opsat-v3/propagation/props/numeric-inequality/all)

(defsection @opsat-v3-dev/propagation/props/numeric-inequality (:title "Inequality propagation")
  "This section describes constraint-system's support for inequality
predicates."
  (make-propagator/lt function)
  (make-propagator/le function))

(defvar *lt-propagator-type* :bound)
(defvar *le-propagator-type* :bound)

(defun make-propagator/lt (left right
                           &optional (propagator-type *lt-propagator-type*))

  (ecase propagator-type
    (:bound
     (make-lt-propagator/bound left right))))

(defun make-propagator/le (left right
                           &optional (propagator-type *le-propagator-type*))

  (ecase propagator-type
    (:bound
     (make-le-propagator/bound left right))))
