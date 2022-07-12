;;; -*- Mode:Common-Lisp; Package:cl-user; Base:10 -*-

;;; Copyright (c) 1999 - 2012 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

;;; Authors:
;;;   David Wang

(in-package :cl-user)

(asdf:defsystem #:make-dependency-diagram
  :components ((:file "package")
               (:file "dependency-utils" :depends-on ("package"))
			   (:file "make-dependency-diagram" :depends-on ("package" "dependency-utils"))
               (:file "make-dependency-listing" :depends-on ("package" "dependency-utils"))
			   (:file "make-dependency-diagram-test" :depends-on ("package" "make-dependency-diagram")))
  
  :depends-on (#:simple-dot #:asdf)
)
