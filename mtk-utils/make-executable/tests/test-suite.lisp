(in-package :test-make-executable)

(def-suite :make-executable :description "Test suite for the make-executable package.")

(def-suite :make-executable-utils :in :make-executable :description "Test suite for the make-executable package.")

(in-suite :make-executable-utils)

(def-test build-example-exec-system ()
  (load (asdf:system-relative-pathname 'example-exec-system "deliver.lisp"))
  #+mswindows
  (progn
    (example-exec-system::deliver-win)
    (is (probe-file (asdf:system-relative-pathname 'example-exec-system "bin/windows/example-exec.dxl"))))
  #+linux
  (progn
    (example-exec-system::deliver-linux64)
    (is (probe-file (asdf:system-relative-pathname 'example-exec-system "bin/linux64/example-exec.dxl")))))
