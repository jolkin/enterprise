(uiop:define-package #:rmpl/package
    (:use #:cl
          #:rmpl/doc
          #:rmpl/environment)
  (:shadow #:find-package))

(in-package #:rmpl/package)

(defsection @rmpl/package (:title "Packages")
  "Functions to interact with packages in RMPL environments."
  (ensure-package function)
  (find-package function))

(defun ensure-package (name &rest args &key (environment *environment*) &allow-other-keys)
  "Ensure that the package NAME exists in ENVIRONMENT."
  (apply #'environment-ensure-package environment name (uiop:remove-plist-key :environment args)))

(defun find-package (package-designator &key (environment *environment*))
  (environment-find-package environment package-designator))
