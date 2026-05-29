;;;; Script to build documentation.

(in-package #:cl-user)

(require :asdf)

(let ((*compile-print* nil)
      (*compile-verbose* nil))
  (asdf:load-system :3bmd))

(let ((build-dir (merge-pathnames "../build/doc/" *load-truename*)))
  (ensure-directories-exist build-dir)
  (with-open-file (s (merge-pathnames "index.html" build-dir)
                     :direction :output
                     :if-exists :supersede)
    (3bmd:parse-and-print-to-stream (merge-pathnames "../README.md" *load-truename*)
                                    s)))
