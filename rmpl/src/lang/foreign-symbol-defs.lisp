;;; This file defines all the symbols used as part of the RMPL language (i.e.,
;;; what users write in RMPL files) that come from other packages. Unlike the
;;; symbols in symbol-defs.lisp, these will *not* be rehomed.

(uiop:define-package #:rmpl/lang/foreign-symbol-defs
    (:use #:cl)
  (:shadowing-import-from #:odo
                          .
                          #1=(#:+
                              #:-
                              #:*
                              #:/
                              #:=
                              #:and
                              #:not))
  ;; From cl
  (:export
   #:&key
   #:&optional
   #:&rest
   #:boolean
   #:declare
   #:integer
   #:let
   #:let*
   #:make-instance
   #:list
   #:member
   #:nil
   #:real
   #:t)

  ;; From odo
  (:export . #1#))

(cl:in-package #:rmpl/lang/foreign-symbol-defs)
