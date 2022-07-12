(require "asdf")

(pushnew :ipopt *features*)
(pushnew :lpsolve *features*)

(asdf:test-system "num-opt")
(asdf:test-system "num-opt/expressions")
