(require "asdf")

(load "dependencies.lisp")

(ql:quickload :fiveam)

(asdf:test-system :temporal-networks)
(asdf:test-system :temporal-controllability)
