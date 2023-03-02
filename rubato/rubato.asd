(in-package #:asdf-user)

(asdf:defsystem "rubato"
  :name "Rubato"
  :maintainer "MIT MERS Group"
  :version "0.5.3"
  :depends-on ("alexandria"
               "chance-constraint"
               "float-features"
               "iterate"
               "num-opt"
               "probability-distribution"
               "temporal-controllability"
               "temporal-networks")

  :pathname "source"
  :serial t
  :components (;; Libraries
               (:module "utilities"
                :components ((:file "package")
                             (:file "infinity")
                             (:file "bimap")
                             (:file "temporal-networks")
                             (:file "cycles")
                             (:file "variables")
                             (:file "expressions")
                             (:file "rubato-mappings")))
               (:module "solvers"
                :components ((:file "package")
                             (:file "stnu-controllability")
                             (:file "nonlinear-programming")
                             (:file "variable-enumeration")))

               ;; Public interface
               (:module "public"
                :components ((:file "package")
                             (:file "run-rubato")
                             (:file "tn-checkers")))
               (:file "package")

               ;; Alternate implementations of public interface
               (:module "hierarchical"
                :components ((:file "package")
                             (:file "1-temporal-controllability")
                             (:file "2-risk-allocation")
                             (:file "3-disjunctive-search")
                             (:file "top-level")))
               (:module "monolithic"
                :components ((:file "package")
                             (:file "static")
                             (:file "dynamic")))
               (:module "monolithic-old"
                :components ((:file "package")
                             (:file "manipulate-stnu")
                             (:file "manipulate-constraint-program")
                             (:file "check-consistency"))))

  :in-order-to ((test-op (load-op "rubato/tests")))
  :perform (test-op (op c)
             (unless (symbol-call '#:fiveam '#:run!
                                  (find-symbol* '#:rubato '#:rubato/tests))
               (error "Test failure"))))

(asdf:defsystem "rubato/tests"
  :version "0.5.3"
  :depends-on ("alexandria"
               "chance-constraint"
               "fiveam"
               "float-features"
               "iterate"
               "num-opt"
               "probability-distribution"
               "rubato"
               "temporal-networks")

  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "infinity")
               (:file "test-suites")
               (:module "solvers"
                :components ((:file "package")
                             (:file "stnu-controllability-scenarios")
                             (:file "stnu-controllability")
                             (:file "nonlinear-programming")
                             (:file "variable-enumeration")))
               (:module "public"
                :components ((:file "package")
                             (:file "common")
                             (:file "static")
                             (:file "dynamic")
                             (:file "tn-checkers")))))

(asdf:defsystem "rubato/benchmarks"
  :depends-on ("alexandria"
               "chance-constraint"
               "float-features"
               "iterate"
               "num-opt"
               "probability-distribution"
               "rubato"
               "temporal-networks")

  :pathname "benchmarks"
  :serial t
  :components ((:file "package")
               (:file "infinity")
               (:file "random-state")
               (:file "normal-cdf-inverse")
               (:file "xeva-scenarios")))
