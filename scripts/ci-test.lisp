(require "asdf")

(load "scripts/dependencies.lisp")

(asdf:test-system :temporal-networks)
(asdf:test-system :temporal-controllability)
