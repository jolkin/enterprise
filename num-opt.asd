;;; -*- Mode:Common-Lisp -*-

;;; Copyright (c) 2014-2022 Enrique Fernandez, Eric Timmons, Andrew Wang, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Enrique Fernandez, Andrew Wang.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package #:asdf-user)

(asdf:defsystem #:num-opt
  :name "Numeric Optimization Package"
  :version (:read-file-form "num-opt/version.lisp-expr")
  :description "MERS Toolkit: numeric optimization"
  :author "MERS Group"
  :maintainer "MIT MERS Group"
  :pathname "num-opt"
  :components ((:module "utils"
                        :components ((:file "utils")))
               (:module "models"
                        :serial t
                        :components ((:file "package")
                                     (:file "observer")
                                     (:file "variables")
                                     (:file "problems" :depends-on ("variables"))
                                     (:file "constraints")
                                     (:file "objectives")
                                     (:file "solution" :depends-on ("problems")))
                        :depends-on ("utils"))
               (:module "solvers"
                        :components ((:file "solver")
                                     (:module "ipopt"
                                              :if-feature :ipopt
                                              :components ((:file "ipopt-backend"))
                                              :depends-on ("solver"))
                                     (:module "cplex"
                                      :components ((:file "cplex-backend"))
                                      :depends-on ("solver"))
                                     (:module "lpsolve"
                                              :if-feature :lpsolve
                                              :components ((:file "lpsolve-backend"))
                                              :depends-on ("solver"))
                                     (:file "package" :depends-on ("ipopt" "cplex"
                                                                           "lpsolve"))))
               (:file "package" :depends-on ("models" "solvers")))
  :in-order-to ((test-op (load-op :num-opt/tests)))
  :perform (test-op (op c)
                    (unless (funcall (read-from-string "fiveam:run!") :num-opt/solvers)
                      (error "Test failure!")))
  :depends-on (#:num-opt/expressions
               "float-features"
               (:version "uiop" "3.3.5")
               (:feature :ipopt #:ipopt-cffi)
               (:version #:cplex-cffi "0.4.0")
               (:version "claw-cplex" "0.2.0")
               (:feature :lpsolve #:lpsolve-cffi)))

(asdf:defsystem #:num-opt/tests
  :name "Numeric Optimization Package Tests"
  :version (:read-file-form "num-opt/version.lisp-expr")
  :description "MERS Toolkit: numeric optimization tests"
  :author "MERS Group"
  :maintainer "MIT MERS Group"
  :pathname "num-opt"
  :components ((:module "solvers"
                        :components ((:file "test-framework")
                                     (:module "ipopt"
                                              :pathname "ipopt/tests"
                                              :if-feature :ipopt
                                              :serial t
                                              :components ((:file "test-framework")
                                                           (:file "quadratic")
                                                           (:file "hs071"))
                                              :depends-on ("test-framework"))
                                     (:module "cplex"
                                      :pathname "cplex/tests"
                                      :serial t
                                      :components ((:file "test-framework")
                                                   (:file "no-constraints")
                                                   (:file "one-constraint")
                                                   (:file "infeasible")
                                                   (:file "quadratic")
                                                   (:file "quadratic-constraints")
                                                   (:file "socp")
                                                   (:file "indicator-constraints"))
                                      :depends-on ("test-framework"))
                                     (:module "lpsolve"
                                              :pathname "lpsolve/tests"
                                              :if-feature :lpsolve
                                              :serial t
                                              :components ((:file "test-framework")
                                                           (:file "linear")
                                                           (:file "milp"))
                                              :depends-on ("test-framework")))))
  :depends-on (#:num-opt
               #:fiveam))

(asdf:defsystem #:num-opt/expressions
  :name "Numeric Optimization Package Expressions"
  :version (:read-file-form "num-opt/version.lisp-expr")
  :description "MERS Toolkit: numeric optimization Expressions"
  :author "MERS Group"
  :maintainer "MIT MERS Group"
  :depends-on (#:iterate
               #:probability-distribution)
  :pathname "num-opt"
  :components ((:module "expressions"
                        :components ((:file "package")
                                     (:file "expressions" :depends-on ("package"))
                                     (:file "variables" :depends-on ("package"
                                                                     "expressions"))
                                     (:module "algebraic-expressions"
                                              :components ((:file "plus")
                                                           (:file "minus")
                                                           (:file "times")
                                                           (:file "division" :depends-on ("times"))
                                                           (:file "exponent"))
                                              :depends-on ("variables" "expressions"))
                                     (:file "fn-expr" :depends-on ("variables"
                                                                   "algebraic-expressions"))
                                     (:file "evaluation" :depends-on ("package")))))
  :in-order-to ((test-op (load-op :num-opt/expressions-tests)))
  :perform (test-op (op c)
                    (unless (funcall (read-from-string "fiveam:run!") :num-opt/expressions)
                      (error "Test failure!"))))

(asdf:defsystem #:num-opt/expressions-tests
  :name "Tests for Numeric Optimization Package Expressions"
  :version (:read-file-form "num-opt/version.lisp-expr")
  :description "MERS Toolkit: numeric optimization Expressions tests"
  :author "MERS Group"
  :maintainer "MIT MERS Group"
  :serial t
  :pathname "num-opt/expressions/tests"
  :components ((:file "package")
               (:file "test-framework")
               (:file "test-algebraic-expressions")
               (:file "test-functions")
               (:file "test-derivatives"))
               ;;; Disabled for now because the interface will
               ;;; probably change quite a bit.
               ;; (:file "test-derivatives-custom")
  :depends-on (#:fiveam
               #:num-opt/expressions))
