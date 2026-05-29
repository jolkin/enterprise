;;; -*- Mode:Common-Lisp -*-

;; Generate all docs and put them in docs/
;;
;; Each system gets its own subdirectory. Eg. opsat-v3 docs live in docs/opsat-v3

(require "asdf")

(load "scripts/dependencies.lisp")

;; 40ants is being annoying
(asdf:load-system :odo/doc)
(odo/doc:generate-docs)

(ql:quickload :opsat-v3)
(ql:quickload :opsat-v3+mgl-pax)
(opsat-v3/doc-gen:update-html "docs/opsat-v3")

;; mgl-pax is being annoying
(ql:quickload :rmpl)
(rmpl/doc:update-html "docs/rmpl")
