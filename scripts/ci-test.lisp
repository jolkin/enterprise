(require "asdf")

;; libraries
(asdf:test-system :abstract-data-types)
(asdf:test-system :chance-constraint)
(asdf:test-system :constraint-system)
(asdf:test-system :itc)
(asdf:test-system :itc-v2)
(asdf:test-system :mtk-executive)
;; (asdf:test-system :mtk-mcclim-dot)
(asdf:test-system :mtk-utils)
(asdf:test-system :odo)
(asdf:test-system :probability-distribution)
(asdf:test-system :rmpl)
(asdf:test-system :rubato)
;; (asdf:test-system :simple-dot)
(asdf:test-system :temporal-networks)
(asdf:test-system :temporal-controllability)
;; require installed solvers
;; (asdf:test-system :opsat-v3)
(asdf:test-system :claw-cplex)
(asdf:test-system :cplex-cffi)
(asdf:test-system :ipopt-cffi)
;; (asdf:test-system :lpsolve-cffi)
(asdf:test-system :num-opt)

;; executives
(asdf:test-system :kirk-v2)
;; FIXME broken bc it depends on this branch of Odo which was never merged
;; https://git.mers.csail.mit.edu/mars-toolkit/odo/-/tree/165-add-bayes-net
;; (asdf:test-system :pike)
