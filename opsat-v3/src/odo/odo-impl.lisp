(uiop:define-package #:opsat-v3/odo/odo-impl
    (:use #:cl
          #:odo/impl)
  (:export #:opsat-v3-odo-impl/copying
           #:opsat-v3-odo-impl/safe))

(in-package #:opsat-v3/odo/odo-impl)

(defclass opsat-v3-odo-impl/copying (odo-ref-impl/constraint
                                     odo-ref-impl/domain
                                     odo-ref-impl/predicate)
  ())

(defclass opsat-v3-odo-impl/safe (odo-ref-impl/domain
                                  odo-ref-impl/variable
                                  odo-ref-impl/conditional-variable
                                  odo-ref-impl/state-space
                                  odo-ref-impl/predicate
                                  odo-ref-impl/constraint
                                  odo-ref-impl/csp
                                  odo-ref-impl/objective/attribute)
  ())
