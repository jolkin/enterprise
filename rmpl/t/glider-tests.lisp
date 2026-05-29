(uiop:define-package #:rmpl/test/glider
    (:use #:cl
          #:fiveam)
  (:import-from #:rmpl))

(in-package #:rmpl/test/glider)

(def-suite :rmpl/glider :in :rmpl)
(in-suite :rmpl/glider)

(def-test test-load ()
  (finishes
    (load-rmpl (asdf:system-relative-pathname :rmpl "examples/cog-rob-summer-school/kirk-test.rmpl"))))
