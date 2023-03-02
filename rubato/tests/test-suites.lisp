(in-package #:rubato/tests)

(def-suite rubato)

(def-suite rubato/solvers
           :in rubato)

(def-suite rubato/solvers/stnu-controllability
           :in rubato/solvers)

(def-suite rubato/solvers/nonlinear-programming
           :in rubato/solvers)

(def-suite rubato/solvers/variable-enumeration
           :in rubato/solvers)

(def-suite rubato/public
           :in rubato)

(def-suite rubato/public/static
           :in rubato/public)

(def-suite rubato/public/dynamic
           :in rubato/public)

(def-suite rubato/public/tn-checkers
           :in rubato/public)
