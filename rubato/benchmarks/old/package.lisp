;;;; This package is an archive of old benchmarking code that is now
;;;; obsolete and doesn't run. If you reactivate it and move it
;;;; somewhere else, remember to update the package name in all the
;;;; files.

(in-package #:common-lisp-user)

(defpackage #:rubato/benchmarks/old
  (:use #:common-lisp)

  (:import-from #:rubato/public
                #:run-static-rubato
                #:run-dynamic-rubato
                #:static-rubato-checker
                #:dynamic-rubato-checker))
