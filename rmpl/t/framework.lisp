(uiop:define-package #:rmpl/test
    (:use #:cl
          #:fiveam)
  (:import-from #:rmpl))

(in-package #:rmpl/test)

(def-suite :rmpl :description "RMPL Test suite.")
