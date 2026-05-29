;;; Authors:
;;;   David Wang

;;; This file provides an example of how to use the package MAKE-DEPENDENCY-DIAGRAM.
;;; This file MUST be MANUALLY loaded. In order to prevent cluttering up the namespace
;;; of this package, it is NOT included in the ASDF defsystem form of MAKE-DEPENDENCY-DIAGRAM.

;;; HOW TO USE MAKE-DEPENDENCY-DIAGRAM:
;;; 1. Ensure your system can be loaded.
;;;    Make sure ALL of the dependencies have been downloaded and your system compiles.
;;;    If the MTK manager still exists, the command (mtk:load-system 'your-system-name) should do it.
;;; 2. Run the (make-dependency-diagram) function:
;;;    (make-dependency-diagram 'your-system-name "path-and-file-name-of-generated-dot-file")
;;;    A .DOT and a .PDF file of the same name will be created in the path you specified.
;;;    The function takes several keyword parameters allowing you to change the look of the output.
;;;    The most important of these is :style, which can be either :source or :system.

(in-package #:make-dependency-diagram)

(defun make-kirk-dependency-diagrams ()
  ;; loading the system is NOT actually necessary, we do it here to take advantage
  ;; of the machinery provided by the MTK workspace manager to download 3rd party dependencies.
  (mtk:load-system 'kirk)
  ;; The following calls to (make-dependency-diagram) use the simple-dot package, which ensures
  ;; parent-directories leading to your output file are created. Normally, this is not guaranteed.
  ;; For example, when creating the file "\new-folder1\file.txt", (make-dependency-diagram) will
  ;; create "new-folder1", if it does not already exist.
  (make-dependency-diagram 'kirk (asdf:system-relative-pathname 'make-dependency-diagram "tmp/kirk-source-dependencies") :style :source)
  (make-dependency-diagram 'kirk (asdf:system-relative-pathname 'make-dependency-diagram "tmp/kirk-system-dependencies") :style :system)
  ;; The following call does NOT ensure parent-directories exist. You must create the "tmp" folder first.
  (all-system-dependencies-to-file 'kirk (asdf:system-relative-pathname 'make-dependency-diagram "tmp/kirk-system-dependencies.csv")))

(defun make-pike-dependency-diagrams ()
  ;; loading the system is NOT actually necessary, we do it here to take advantage
  ;; of the machinery provided by the MTK workspace manager to download 3rd party dependencies.
  (mtk:load-system 'pike)
  (make-dependency-diagram 'pike (asdf:system-relative-pathname 'make-dependency-diagram "tmp/pike-source-dependencies") :style :source)
  (make-dependency-diagram 'pike (asdf:system-relative-pathname 'make-dependency-diagram "tmp/pike-system-dependencies") :style :system)
  (all-system-dependencies-to-file 'pike (asdf:system-relative-pathname 'make-dependency-diagram "tmp/pike-system-dependencies.csv")))

(defun make-tburton-dependency-diagrams ()
  ;; loading the system is NOT actually necessary, we do it here to take advantage
  ;; of the machinery provided by the MTK workspace manager to download 3rd party dependencies.
  (mtk:load-system 'tburton)
  (make-dependency-diagram 'tburton (asdf:system-relative-pathname 'make-dependency-diagram "tmp/tburton-source-dependencies") :style :source)
  (make-dependency-diagram 'tburton (asdf:system-relative-pathname 'make-dependency-diagram "tmp/tburton-system-dependencies") :style :system)
  (all-system-dependencies-to-file 'tburton (asdf:system-relative-pathname 'make-dependency-diagram "tmp/tburton-system-dependencies.csv")))
