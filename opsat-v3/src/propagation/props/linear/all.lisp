(uiop:define-package #:opsat-v3/propagation/props/linear/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/linear/bounds))

(in-package :opsat-v3/propagation/props/linear/all)

(defsection @opsat-v3-dev/propagation/props/linear (:title "Linear propagation")
  "This section describes constraint-system's support for the linear
predicate."
  (make-propagator/linear-ge function)
  (make-propagator/linear-gt function)
  (make-propagator/linear-le function)
  (make-propagator/linear-lt function)
  (make-propagator/linear-eq function)
  (make-propagator/linear-ne function))

(defvar *linear-propagator-type* :bounds)

(defun make-propagator/linear-ge (coeffs vars val
                                  &optional (propagator-type *linear-propagator-type*))
  (ecase propagator-type
    (:bounds
     (make-ge-bounds-propagator (coerce coeffs 'vector)
                                (coerce vars 'vector)
                                val))))

(defun make-propagator/linear-gt (coeffs vars val
                                  &optional (propagator-type *linear-propagator-type*))
  (ecase propagator-type
    (:bounds
     (make-gt-bounds-propagator (coerce coeffs 'vector)
                                (coerce vars 'vector)
                                val))))

(defun make-propagator/linear-le (coeffs vars val
                                  &optional (propagator-type *linear-propagator-type*))
  (ecase propagator-type
    (:bounds
     (make-le-bounds-propagator (coerce coeffs 'vector)
                                (coerce vars 'vector)
                                val))))

(defun make-propagator/linear-lt (coeffs vars val
                                  &optional (propagator-type *linear-propagator-type*))
  (ecase propagator-type
    (:bounds
     (make-lt-bounds-propagator (coerce coeffs 'vector)
                                (coerce vars 'vector)
                                val))))

(defun make-propagator/linear-ne (coeffs vars val
                                  &optional (propagator-type *linear-propagator-type*))
  (ecase propagator-type
    (:bounds
     (make-ne-bounds-propagator (coerce coeffs 'vector)
                                (coerce vars 'vector)
                                val))))

(defun make-propagator/linear-eq (coeffs vars val
                                  &optional (propagator-type *linear-propagator-type*))
  (ecase propagator-type
    (:bounds
     (make-eq-bounds-propagator (coerce coeffs 'vector)
                                (coerce vars 'vector)
                                val))))
