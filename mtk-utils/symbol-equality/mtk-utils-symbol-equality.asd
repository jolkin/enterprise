;;; -*- Mode:Common-Lisp; Package:cl-user; Base:10 -*-

;;; Copyright (c) 1999 - 2009 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(asdf:defsystem #:mtk-utils-symbol-equality
  :version "0.1.0"
  :components ((:file "package")
               (:file "symbol-equality" :depends-on ("package"))
               (:file "symbol-equality-test" :depends-on ("package" "symbol-equality")))
  :depends-on ())
