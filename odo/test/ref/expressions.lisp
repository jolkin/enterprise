(in-package #:odo/test)

(def-suite :odo/ref/expressions :in :odo/ref)

(in-suite :odo/ref/expressions)

(test test/expressions
  (test-expressions-implementation))
