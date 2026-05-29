;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-15 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)


;;;   ***
;;;   ***   Default STN
;;;   ***

;;; Creates a default STN
(eval-when (:load-toplevel :execute)
  (make-instance 'STN :name 'Default-STN
                 :start-name 'START))
