(in-package :common-lisp-user)

(defpackage #:numeric-optimization/expressions
  (:nicknames
   #:num-opt/expr
   #:num-opt/expressions)
  (:use
   #:common-lisp
   #:iterate
   #:probability-distribution)
  (:export
   make-variable

   e+
   e-
   e*
   e/
   eexpt
   eexp
   enormal
   efun
   ecdf

   value-of-variable
   variable-grounding
   make-hash-table-grounding

   expr-var
   expression

   evaluate
   evaluateD
   #:name))
