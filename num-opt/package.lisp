(in-package :common-lisp-user)

(uiop:define-package #:num-opt
    (:nicknames #:no
                #:numeric-optimization)
  (:use #:num-opt/models
        #:num-opt/solvers
        #:num-opt/expressions)
  (:reexport #:num-opt/models
             #:num-opt/solvers
             #:num-opt/expressions))
