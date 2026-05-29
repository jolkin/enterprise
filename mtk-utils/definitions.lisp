;;; -*- Mode:Common-Lisp; Package:mtk-utils; Base:10 -*-

(in-package :mtk-utils)

;; A macro to only redefine a constant if it's being defined differently!
;; Please note that this is very important for SBCL, which does very
;; strict constant checking. Taken from SBCL manual.
;; Please see this for more information:
;;
;;      http://www.sbcl.org/manual/#Defining-Constants
(defmacro define-constant (name value &optional doc)
  `(defconstant ,name (if (boundp ',name) (symbol-value ',name) ,value)
                      ,@(when doc (list doc))))
