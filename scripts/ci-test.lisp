(require "asdf")

(ql:quickload :parse-number)
(ql:quickload :log4cl)
(ql:quickload :trivial-garbage)
(ql:quickload :cl-ppcre)
(ql:quickload :alexandria)
(ql:quickload :float-features)

(asdf:test-system :temporal-networks)
(asdf:test-system :temporal-controllability)
