(in-package #:common-lisp-user)

(defpackage #:rubato/tests
  (:use #:common-lisp)

  (:import-from #:fiveam
                #:def-suite)

  (:import-from #:float-features
                #:double-float-negative-infinity
                #:double-float-positive-infinity)

  (:export #:rubato
           #:rubato/solvers
           #:rubato/public))
