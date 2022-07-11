;;;; Build the rmplc executable
;;;;
;;;; Assumes that ASDF's search paths are correctly set up to find RMPL and its
;;;; dependencies.

(require :asdf)

(sb-ext:unlock-package :sb-alien)

(ensure-directories-exist (asdf:system-relative-pathname :rmpl "bin/"))

(when (uiop:os-windows-p)
  (uiop:copy-file (asdf:system-relative-pathname :rmpl "License.rtf")
                  (asdf:system-relative-pathname :rmpl "bin/License.rtf")))

(asdf:make :rmpl-bin/rmplc)
