(in-package :common-lisp-user)

(uiop:define-package #:num-opt/models
  (:nicknames #:numeric-optimization/models)
  (:local-nicknames (#:float #:float-features))
  (:use #:cl
        #:num-opt/utils
        #:num-opt/expressions)
  (:export
   ;; Constraint types.
   #:expression-constraint
   #:linear-constraint
   #:quadratic-constraint
   #:indicator-constraint

   ;; Querying constraints.
   #:equality?
   #:indicator-variable
   #:complemented

   ;; Objective types.
   #:linear-objective
   #:quadratic-objective
   #:expression-objective

   ;; querying objectives.
   #:maximize?

   ;; Querying and modifying the coefficients of linear objectives and
   ;; constraints.
   #:linear-coefficient
   #:linear-coefficient-map

   ;; Querying and modifying the coefficients of quadratic objectives
   #:quadratic-coefficient
   #:quadratic-coefficient-map

   ;; Querying objectives and constraints
   #:expression

   ;; Variable types.
   #:continuous-variable
   #:integer-variable
   #:binary-variable

   ;; Querying constraints and variables.
   #:lower-bound
   #:upper-bound

   ;; Problem types
   #:num-opt-problem

   ;; Variable manipulation
   #:add-variable!
   #:do-variables
   #:number-of-variables

   ;; Querying most things
   #:name

   ;; Objective manipulation
   #:objective

   ;; Constraint manipulation
   #:add-constraint!
   #:number-of-constraints
   #:do-constraints

   ;; Solution types
   #:standard-solution

   ;; Querying solution
   #:status-code
   #:objective-value
   #:assignment

   ;; Deprecated functions
   #:make-num-opt-problem
   #:add-continuous-variable!
   #:add-integer-variable!))
