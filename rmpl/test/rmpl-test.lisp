(uiop:define-package #:rmpl-test/rmpl-test
    (:nicknames #:rmpl-test)
  (:use #:cl
        #:rmpl-test/exports
        #:rmpl-test/framework)
  (:reexport #:rmpl-test/exports))

(in-package #:rmpl-test)
