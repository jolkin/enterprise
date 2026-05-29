;;;; Provides common functionality to all scripts.

(defpackage #:opsat-v3-scripts
  (:use #:cl))

(in-package #:opsat-v3-scripts)

(require :asdf)

(defvar *script-file-pathname* *load-truename*
  "The pathname to this file.")

(defvar *root-pathname* (uiop:pathname-parent-directory-pathname
                         (uiop:pathname-directory-pathname *script-file-pathname*))
  "The pathname to the root directory of the repo.")

(defvar *build-root-pathname* (merge-pathnames "build/"
                                               *root-pathname*)
  "The pathname to the root of the build directory. Defaults to build/ inside
*ROOT-PATHNAME*")

(defvar *default-output-translations* nil)

(defun setup-asdf ()
  (let ((build-cache (merge-pathnames "cl-cache" *build-root-pathname*)))
    (setf *default-output-translations* `((t (,(namestring build-cache) :implementation :**/ :*.*.*))))))

(setup-asdf)

(defun delete-scripts-package ()
  (delete-package :opsat-v3-scripts)
  (setf uiop:*image-dump-hook* (remove 'delete-scripts-package uiop:*image-dump-hook*)))

(uiop:register-image-dump-hook 'delete-scripts-package)
