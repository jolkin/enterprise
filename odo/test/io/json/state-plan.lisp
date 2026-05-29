(in-package #:odo/test)

;;(fiveam:def-suite :odo/ref/io/json :in :odo/test)

(fiveam:in-suite :odo/ref/io/json)

(defun test-state-plan-io-old ()
  (let* ((state-plan (odo:make-state-plan)))
    (test-json-round-trip state-plan)))

(defun test-state-plan-io ()
  (let* ((pathname (asdf:system-relative-pathname :odo "test/test-plan.json"))
         (out (odo:deserialize pathname :format :json)))
    (break "inspect out")))
