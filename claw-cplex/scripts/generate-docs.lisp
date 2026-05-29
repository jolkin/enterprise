(require "asdf")

(asdf:load-system "claw-cplex/doc-generator")

(claw-cplex::generate-docs)
