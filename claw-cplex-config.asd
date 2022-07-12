(asdf:defsystem "claw-cplex-config"
  :description "Configuration for claw-cplex system"
  :author "Model-based Embedded and Robotic Systems Group, MIT"
  :license "BSD-2"
  :version (:read-file-form "claw-cplex/version.lisp-expr")
  :pathname "claw-cplex/src/"
  :components ((:file "config")))
