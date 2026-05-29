;;; -*- Mode:Common-Lisp; Package:cl-user; Base:10 -*-

;;; Copyright (c) 1999 - 2012 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :cl-user)

(asdf:defsystem #:test-make-executable
                :components ((:file "test-make-executable-package")
                             (:file "test-suite" :depends-on ("test-make-executable-package"))
                             (:file "test-utils" :depends-on ("test-make-executable-package" "test-suite")))
                :depends-on (#:fiveam #:make-executable #:example-exec-system))
