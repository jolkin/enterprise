(require "asdf")

(load "scripts/dependencies.lisp")

(asdf:test-system :abstract-data-types)
(asdf:test-system :constraint-system)
(asdf:test-system :itc-v2)
(asdf:test-system :mtk-utils)
(asdf:test-system :odo)
(asdf:test-system :opsat-v3)
(asdf:test-system :probability-distribution)
(asdf:test-system :rmpl)
(asdf:test-system :simple-dot)
(asdf:test-system :temporal-networks)
(asdf:test-system :temporal-controllability)
;; require installed solvers
;; (asdf:test-system :claw-cplex)
;; (asdf:test-system :cplex-cffi)
;; (asdf:test-system :ipopt-cffi)
;; (asdf:test-system :lpsolve-cffi)
;; (asdf:test-system :num-opt)

(sb-posix:exit 0)
