;;;; Load RMPL
;;;;
;;;; Assumes that ASDF's search paths are correctly set up to find RMPL and its
;;;; dependencies.

(require :asdf)

(asdf:load-system :rmpl)
