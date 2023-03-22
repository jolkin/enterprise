;;; This file defines all the symbols used as part of the RMPL language (i.e.,
;;; what users write in RMPL files) that do not come from other packages. In
;;; order to make backtraces and such more readable, all of these symbols will
;;; be rehomed to the rmpl/lang package.

(uiop:define-package #:rmpl/lang/symbol-defs
    (:use)
  (:export
   #:*default-temporal-constraint-from*
   #:*default-temporal-constraint-to*
   #:at
   #:choose-one
   #:decrease
   #:defclass
   #:define-control-program
   #:define-control-program-generic
   #:define-initial-state
   #:define-model
   #:defpackage
   #:duration
   #:effect
   #:end-of
   #:in-package
   #:increase
   #:is-rmpl-event-p
   #:noop
   #:over
   #:parallel
   #:primitive
   #:relaxable
   #:requires
   #:sequence
   #:simple
   #:simple-parallel
   #:simple-sequence
   #:start-of
   #:simple-temporal
   #:uncontrollable
   #:with-temporal-constraint))

(cl:in-package #:rmpl/lang/symbol-defs)
