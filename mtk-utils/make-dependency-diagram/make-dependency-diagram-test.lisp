;;; -*- Mode:Common-Lisp; Package:cl-user; Base:10 -*-

;;; Copyright (c) 1999 - 2012 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package #:make-dependency-diagram)

(defun test-make-dependency-diagram-test1 ()
  (make-dependency-diagram 'kirk (cl-user::mars-pathname "MTK-utils/make-dependency-diagram/test.pdf") :verbose t) )

(defun make-dependency-diagram-mtk-graph ()
  (make-dependency-diagram 'mtk-graph (cl-user::mars-pathname "Graph/mtk-graph.pdf") :verbose t) )