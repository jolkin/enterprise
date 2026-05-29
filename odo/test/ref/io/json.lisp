(in-package #:odo/test)

(def-suite :odo/ref/io/json :in :odo/ref/io)
(in-suite :odo/ref/io/json)

(test state-plan
  (test-state-plan-io))
