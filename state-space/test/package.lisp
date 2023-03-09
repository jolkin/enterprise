(uiop:define-package #:state-space/test
  (:use #:cl
        #:fiveam
        #:state-space))

(in-package #:state-space/test)

(def-suite :state-space :description "State Space tests suite.")
