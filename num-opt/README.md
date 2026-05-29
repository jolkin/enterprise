# Numeric Optimization Package#
[![pipeline status](https://git.mers.csail.mit.edu/mars-toolkit/num-opt/badges/master/pipeline.svg)](https://git.mers.csail.mit.edu/mars-toolkit/num-opt/-/commits/master) [![coverage report](https://git.mers.csail.mit.edu/mars-toolkit/num-opt/badges/master/coverage.svg)](https://git.mers.csail.mit.edu/mars-toolkit/num-opt/-/commits/master)

## Purpose ##

This package attempts to provide a uniform interface to a large number of numeric optimizers, each with differing capabilities. It provides an (hopefully!) intuitive, easy to use front-end API. The backend can be hooked into a number of different solvers.

## Supported Solvers ##

+ CPLEX
+ Ipopt

## Prerequisites ##

This package uses cplex-cffi and ipopt-cffi to provide the CPLEX and IPOPT backends. If you have CPLEX installed on your computer, `:CPLEX` should be on your `*features*` list before this library is loaded. Similarly, `:IPOPT` should be on your `*features*` list if you have IPOPT installed. If these features are missing, the corresponding backend will NOT be loaded.

## Quickstart ##

Here's the no-nonsense introduction to the numeric optimization package.

In this example, we use the CPLEX backend to solve this linear optimization problem:

    maximize 2*x - y
    s.t.
    x + 2*y <= 10
    -10 <= x <= 10
    -10 <= y <= 10

This can be solved by running:

```lisp
(asdf:load-system :num-opt)
;; Tell the CL-USER package to import NUM-OPT
(use-package :num-opt)
;; Make an instance of a numeric optimization problem and store it as the prob variable. 
(defvar prob (make-instance 'num-opt-problem :name :example-problem))
;; Make two variables, X and Y
(defvar x (make-instance 'continuous-variable :name 'x :lower-bound -10 :upper-bound 10))
(defvar y (make-instance 'continuous-variable :name 'y :lower-bound -10 :upper-bound 10))
;; Add the variables to the problem.
(add-variable! prob x)
(add-variable! prob y)
;; Now add one constraint. We make linear constraints because that is all CPLEX can handle.
(defvar c1 (make-instance 'linear-constraint :upper-bound 10))
(setf (linear-coefficient c1 x) 1
      (linear-coefficient c1 y) 2)
(add-constraint! prob c1)
;; Set the objective of the problem. This uses a linear-objective.
(defvar obj (make-instance 'linear-objective :maximize? t))
(setf (linear-coefficient obj x) 2
      (linear-coefficient obj y) -1)
(setf (objective prob) obj)
;; Get a solver instance
(defvar solver (make-instance 'cplex-solver :problem prob))
(defvar status (solve solver))
(defvar solution (get-solution solver))
(defvar objective-value (objective-value solution))
```

In this example, we use the IPOPT backend to solve this nonlinear optimization problem:

    maximize x^2 - 2*x*y
    s.t.
    x^2 + y^2 + x + 4 = 10
    x + 2*y <= 30
    -10 <= x <= 10
    -10 <= y <= 10

This can be solved by running:

```lisp
(asdf:load-system :num-opt)
;; Tell the CL-USER package to import NUM-OPT
(use-package :num-opt)
;; Make an instance of a numeric optimization problem and store it as the prob variable. 
(defvar prob (make-instance 'num-opt-problem :name :example-problem))
;; Make two variables, X and Y
(defvar x (make-instance 'continuous-variable :name 'x :lower-bound -10 :upper-bound 10))
(defvar y (make-instance 'continuous-variable :name 'y :lower-bound -10 :upper-bound 10))
;; Add the variables to the problem.
(add-variable! prob x)
(add-variable! prob y)
;; Now add two constraints. We make expression constraints so that we can specify an arbitrary (nonlinear) constraint.
(add-constraint! prob (make-instance 'expression-constraint :expression (e+ (eexpt x 2) (eexpt y 2) x 4) :equal 10))
(add-constraint! prob (make-instance 'expression-constraint :expression (e+ x (e* 2 y)) :upper-bound 30))
;; Set the objective of the problem. This uses an expression-objective so that we can specify an arbitray nonlinear objective.
(setf (objective prob) (make-instance 'expression-objective :maximize? t :expression (e- (eexpt x 2) (e* 2 x y))))
;; IPOPT needs an initial point to start the optimization from.
(defvar initial-point (make-hash-table))
(setf (gethash x initial-point) 0
      (gethash y initial-point) 0)
;; Get a solver instance
(defvar solver (make-instance 'ipopt-solver :problem prob))
(defvar status (solve solver :initial-point (make-hash-table-grounding initial-point)))
(defvar solution (get-solution solver))
(defvar objective-value (objective-value solution))
```


## Expressions ##

This system containt the expression package. The primary interface of this package allows you to express constraints and objective functions in a natural way, similar to how you would express them in scripting languages such as Matlab or Python. There are a series of special variables that controls how much work is done as the expressions are created. These are discussed in the next section.

An expression consists of an n-ary function applied to n terms. Each term can be another expression, a constant number, or a monomial (single variable). Technically, this means that every argument to an expression generator must be of type `CONTINUOUS-VARIABLE`, `NUMBER`, or `CONTINUOUS-EXPRESSION`.

The standard expressions supported are:

+ `(e+ &rest terms)`
+ `(e- &rest terms)`
+ `(e* &rest terms)`
+ `(e/ &rest terms)`
+ `(ecos term)`
+ `(esin term)`
+ `(etan term)`
+ `(eexp term)`
+ `(eexpt base-term power-term)`

Each of these returns an object of type `CONTINUOUS-EXPRESSION`.

Additionally, an arbitrary function can be turned into a `CONTINUOUS-EXPRESSION` with:

+ `(efun function-handle &rest terms)`

As an example, the expression:

    5 * N(0, 10; x1) + 2 + 3/4 * x2

where `N(0, 10; x1)` represents a gaussian distribution over x1 can be written as:

```lisp
(e+ (e* 5 (efun #'gaussian 0 10 x1)) 2 (e* (/ 3 4) x2))
```
    
Note the use of `(/ 3 4)` instead of `(e/ 3 4)`. Since both terms are constants, this makes it easier on the expression builders.

### Special Variables ###

```lisp
(defvar *detect-linear-expressions?* t)
```
When true, any expression that could potentially be linear (`e+`, `e-`, `e*`, `e/`) will examine its arguments as it is created to determine if all arguments are degree 1 or 0. If so, it will attempt to simplify the expression to extract a linear expression. This _must_ be enabled if you wish to use the expression interface with a linear only solver.

```lisp
(defvar *detect-quadratic-expressions?* nil)
```
Same as above, but attempts to find quadratic expressions. This is useful for using solvers like CPLEX that can only handle linear and quadratic constraints and objectives. Disabled by default is it is currently not implemented.

