;;;; Generate documentation for RMPL.

(require :asdf)

(asdf:load-system :rmpl)

(rmpl/doc:update-html)
