;;; -*- Mode:Common-Lisp; Package:NUM-OPT; Base:10 -*-

;;; Copyright (c) 2014 Enrique Fernandez, Eric M. Timmons, Andrew Wang, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Eric M. Timmons.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :num-opt)


(deftest-suite :num-opt)

(load (asdf:system-relative-pathname :num-opt "tests/test-1.lisp"))
