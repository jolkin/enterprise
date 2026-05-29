(uiop:define-package #:temporal-controllability/test
                     (:use #:cl
                           #:fiveam
                           #:temporal-networks
                           #:temporal-controllability)
                     (:local-nicknames (:tc :temporal-controllability))
                     (:import-from #:temporal-controllability
                                   #:d-edge-from-node
                                   #:d-edge-to-node))

(in-package #:temporal-controllability/test)

(def-suite :temporal-controllability
           :description "Top-level test suite")

(def-suite :temporal-controllability/sc
           :in :temporal-controllability
           :description "Test dynamic controllability")

(def-suite :temporal-controllability/dc
           :in :temporal-controllability
           :description "Test dynamic controllability")

(def-suite :temporal-controllability/delay
           :in :temporal-controllability
           :description "Test delay controllability")

(def-suite :temporal-controllability/variable-delay
           :in :temporal-controllability
           :description "Test variable-delay controllability")
