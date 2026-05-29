;;;; Script to build documentation.

(cl:load (merge-pathnames "common.lisp" *load-truename*))

(in-package #:opsat-v3-scripts)

(pushnew :odo/unset-uninteresting-conditions *features*)

(let ((*compile-print* nil)
      (*compile-verbose* nil)
      (uiop:*uninteresting-compiler-conditions*
        ;; Causes an error on SBCL 2.0.0/ASDF <= 3.3.4
        (remove #+sbcl 'uiop:sb-grovel-unknown-constant-condition #-sbcl nil
                uiop:*usual-uninteresting-conditions*)))
  ;; Load the systems
  (asdf:load-system :opsat-v3)
  ;;(asdf:load-system :opsat-v3+ipopt)
  (asdf:load-system :opsat-v3+mgl-pax))

(opsat-v3/doc-gen:update-html)
