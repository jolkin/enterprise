(require "asdf")

(load "scripts/dependencies.lisp")

(asdf:test-system :abstract-data-types)
(asdf:test-system :itc-v2)
(asdf:test-system :odo)
(asdf:test-system :rmpl)
;; not passing due to missing `dot' in the CLCI image
;; (asdf:test-system :simple-dot)
(asdf:test-system :temporal-networks)
(asdf:test-system :temporal-controllability)
