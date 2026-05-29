(uiop:define-package #:opsat-v3/subsolvers/init
    (:use #:cl
          #:opsat-v3/state-space/all
          #:opsat-v3/search/all
          #:iterate)
  (:shadowing-import-from #:opsat-v3/state-space/all
                          #:copy-state-space)
  (:shadowing-import-from #:opsat-v3/subsolvers/temporal-networks/stn)
  (:shadowing-import-from #:opsat-v3/subsolvers/temporal-networks/stnu)
  (:shadowing-import-from #:opsat-v3/subsolvers/temporal-networks/pstn)
  (:import-from #:odo)
  (:export #:make-final-consistency-checker))

(in-package #:opsat-v3/subsolvers/init)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; WHETHER THE CONSISTENCY CHECKER NEEDS TO OPTIMIZE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun use-optimization-in-consistency-check-p (csp output-variables temporal-network-solver)
  "When the objective function contains continuous variables, or discrete
variables that are not part of the output variables, the consistency
checker should find the optimal solution, and use the resulting objective
value as the optimal bound for the current candidate. In other words, if
the output variables are discrete and cover all the variables appearing in
the objective function, then there is no need for optimization.

If OpSAT is unable to examine the objective function (e.g., it is a raw
function), this will default to returning T."
  (unless (eql (odo:objective-goal csp) :satisfy)
    (or (functionp (odo:objective-function csp))
        (loop :for v :in (get-variables-from-objective-expression csp)
              :thereis (or (not (odo:discrete-domain-p v))
                           (not (member v output-variables))))
        (not (null temporal-network-solver)))))

(defun get-variables-from-objective-expression (csp)
  (let ((objective-fun (odo:objective-function csp)))
    ;; TODO: partially implemented
    (cond
      ((odo:expression-p objective-fun)
       (odo:scope objective-fun
                             :state-space csp))
      ((odo:attribute-objective-function-p objective-fun)
       (mapcar #'car
               (odo:attribute-values-alist objective-fun)))
      ((functionp objective-fun)
       (error "get-variables-from-objective-expression is not implemented for ~
               objective functions of type FUNCTION."))
      ((eql objective-fun nil)
       nil)
      (t
       (error "get-variables-from-objective-expression can't handle this ~
               objective function")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; CHECKS THAT SUBSOLVER CAN HANDLE PROBLEM CONSTRUCTION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun continuous-variables-only-in-temporal-constraints (csp)
  (iter (for c in (odo:constraint-list csp))
        (unless (discrete-or-temporal-p c)
          (break "check c")
          (return nil))
        (finally (return t))))

(defun discrete-or-temporal-p (c)
  "Either the constraint/variable is discrete, or contains an STC or a
probabilistic duration."
  (cond
    ((odo:constraint-p c)
     (let ((expr (odo:expression c)))
       (discrete-or-temporal-p expr)))
    ((odo:expression-p c)
     (or (every #'odo:discrete-domain-p (odo:scope c))
         (and (odo:application-expression-p c)
              (or (stc-operator-p c)
                  (prob-dur-operator-p c)
                  (and (or (eql 'odo:-> (odo:operator c))
                           (eql 'odo:<-> (odo:operator c)))
                       (discrete-or-temporal-p (odo:argument-value c 'left))
                       (discrete-or-temporal-p (odo:argument-value c 'right)))))))
    ((odo:variable-p c)
     (odo:discrete-domain-p c))
    (:otherwise
     (error "Unencountered case in DISCRETE-OR-TEMPORAL-P.~%"))))

(defun stc-operator-p (expr)
  (and (odo:application-expression-p expr)
       (or (eql 'odo:simple-temporal (odo:operator expr))
           (eql 'odo:soft-simple-temporal (odo:operator expr)))))

(defun prob-dur-operator-p (expr)
  (and (odo:application-expression-p expr)
       (eql 'odo:probabilistic-duration (odo:operator expr))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; MAIN CONSTRUCTOR FOR CONSISTENCY CHECKERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun make-final-consistency-checker (csp
                                       output-variables
                                       numeric-solver
                                       temporal-network-solver)
  "Construct a consistency checker lambda function for `MAKE-CSP-SOLVER`.

OpSAT's search process involves calling a consistency checker at each leaf
node of the search tree. The reason for doing so is that leaf nodes may
represent partial assignments, where certain variables are still unassigned.
The consistency checker's job is to try to extend the partial assignment into
a consistent full one. In other words, the full assignment must satisfy any
constraints not already satisfied by the current node's partial assignment.
If the consistency checker can't find such a full assignment, then OpSAT
discards that node from the search tree.

Conceptually then, the consistency checker is trying to solve a sub-CSP that
contains a subset of the original constraints and variables. If those
constraints cover any previously assigned variables, then those variable's
values get substituted as constants in the constraints' expressions. (In the
edge case where the search tree assigns all variables, without performing
propagation, the consistency checker functions as a solution verifier.)

Typically, the point at which the top-level search calls the consistency
checker is when the sub-CSP can be framed as an instance of a certain problem
class, for which subsolvers exist. Therefore, the behavior of a consistency
checker can be conceptualized as follows:

1. Collect all the CSP's constraints, and discard the ones that are already
   satisfied. Identifying these constraints could have been done via
   propagation during search, or the consistency checker could verify each
   constraint individually against the current state space.

2. Make sure the remaining constraints and the variables they cover can be
   handled by the chosen subsolver. For example, an SOCP solver should reject
   cubic constraints, and a temporal network solver should reject general
   linear constraints.

3. Encode those constraints into the solver's input format. Make sure not to
   ask the solver to assign variables in those constraints which have already
   been assigned by the search tree. I.e., when encoding constraints with
   such variables, substitute those variables with their assigned values (as
   constants) instead.

4. Call the solver to find a consistent assignment to those currently
   unassigned variables.

5. If the solver returns a solution, read the assigned values of those
   variables, and assign them in the state space of the leaf node where the
   consistency checker was called.

Currently, OpSAT supports two types of subsolvers to be used in consistency
checkers:

a) Numeric solvers, which address general mathematical programming problems.
   For example, in hybrid planning algorithms, convex or nonlinear programming
   problems often need to be framed over real-valued variables.

b) Temporal network schedulers, which verify the schedulability of temporal
   plans, either via consistency or controllability. They may also be capable
   of generating scheduling policies. While scheduling problems can often be
   framed as mathematical programs, these schedulers can be more efficient and
   maintain more specialized data structures like shortest-path graphs.

The documentation for `MAKE-CSP-SOLVER` lists which options are available for
each type of subsolver.

Note that currently, both subsolver types accept only continuous (real)
variables. (Only under specific circumstances would temporal network
algorithms work for integer event variables.) This leads to a straightforward
search strategy: Branch on discrete variables in the search tree, and at each
leaf, where all discrete variables have been assigned, call the subsolver to
find an assignment to the remaining continuous variables. Thus,
`MAKE-FINAL-CONSISTENCY-CHECKER`'s job is to wrap the appropriate subsolver
function in a lambda that writes whatever solution the subsolver returns into
the leaf node's state space. This lambda gets passed to `MAKE-CSP-SOLVER`,
which will insert it into the `CONSISTENCY-CHECK-CALLBACK` slot of a
`SEARCHER-BASE` object, so that when the search process arrives at a leaf
node, it can simply call that slot.

Now, if the user specifies output variables, then that complicates the
picture. Suppose out of five discrete variables A, B, C, D, E, the user only
wants assignments to the first three A, B, C (a common scenario in mode
estimation). It may be the case that for a given assignment to A, B, C, there
exist multiple consistent extensions to D and E. The naive method of
assigning A through E in the search tree, checking consistency at the leaf,
and discarding the values of D and E would result in multiple solutions
returned with the exact same values of A, B, C.

To prevent duplicate solutions when output variables are specified, the
insight is to treat the search for D and E as a consistency check. After all,
the core function of a consistency checker is to verify the presence of and
return a *single* solution, as opposed to *enumerating all* solutions, which
is the role of a search tree. Thus, if the assigning of D and E is delegated
to a consistency checker instead of the top-level search tree, then the
search process will always find at most one solution for each unique
assignment to A, B, C.

Of course, within that consistency checker, the search for a single solution
will need to step over values of D and E. This can be accomplished by setting
up another search tree that splits on D and E, before continuing with
whatever subsolver might be needed for any continuous variables. Note that
this secondary search tree should be careful not to assign D and E in the
top-level search's state space, which may get returned to the user.
Therefore, when output variables are specified, the consistency checker
operates on a *copy* of the state space that was the leaf of the top-level
search (where A, B, C were assigned).

A further wrinkle is that some continuous variables may be designated for
output, too, but they only get assigned in the second-level search's state
space. Therefore, when the top-level search finishes calling its consistency
checker -- which is really running a search on a copied state space -- it
needs to pull out the continuous output variables' assignments from that
copied state space into its own.

To summarize the behavior when `OUTPUT-VARIABLES` is specified, here is a
listing of where and when different types of variables get assigned:

+ output discrete       + assigned in original state space by top-level search
+ non-output discrete   + assigned in copied state space by second-level search
                        + not assigned in original state space
+ output continuous     + assigned in copied state space by subsolver, which
                            is called by second-level search
                        + assigned in original state space by
                            `CALL-CONSISTENCY-CHECK-CB` after second-level
                            search returns
+ non-output continuous + assigned in copied state space by subsolver
                        + not assigned in original state space

Finally, here are some notes on additional features of consistency checkers
that have not been implemented yet, but would be useful in the future:

+ For CSPs that model uncertainty, the appropriate form of solution should
  not be a full assignment to variables, but rather a policy. Since
  consistency checkers solve sub-CSPs within CSPs, they should also be
  capable of returning policies, to be integrated by OpSAT into solutions to
  the original CSPs. One example would be a QSP with discrete choices that
  define a collection of STNUs. The consistency checker would run strong or
  dynamic controllability to return a scheduling policy, and OpSAT would
  return a choice along with the associated policy.

+ Currently, both types of subsolvers only support continous variables, and
  it so happens that the current architecture of OpSAT requires this for
  completeness. The search tree guarantees exhaustion of discrete variables'
  domains (if finite), while consistency checking returns only one, not all
  solutions. But it could be useful to employ solvers that work on discrete
  variables (as in variants of integer programming). So for the sake of
  completeness, it is worth thinking about how the architecture might change
  to support that.

+ The five conceptual steps outlined above map out a template for how
  consistency checkers should frame sub-CSPs to subsolvers. Currently though,
  each subsolver actually implements this template independently, thus
  duplicating effort. It would be useful to formalize the template, so that
  calls to subsolvers can focus on their respective translation steps instead.

  It's worth noting that if/when we implement the feature of turning off
  propagation in OpSAT's top-level search, then this template may need to
  adapt. In particular, the consistency checker should first verify the
  consistency of constraints involving discrete variables that were assigned
  in the search. Only if none of them are violated, should we proceed with
  calling a subsolver.

+ Currently, OpSAT only supports using one subsolver in the consistency
  checker. It may be useful to combine them or run them simultaneously, e.g.,
  solve some equations involving resources and state variables, and run
  scheduling algorithms on the same state space."

  (let ((consistency-checker (lambda (csp) (values t csp)))
        (with-optimization (use-optimization-in-consistency-check-p
                            csp output-variables temporal-network-solver)))
    (cond
      ;; Numeric solvers handle mathematical programming constraints over
      ;; real-valued variables.
      (numeric-solver
       (when (some (lambda (var)
                     (and (odo:real-domain-p var t)
                          (not (odo:integer-domain-p var t))))
                   (odo:state-space-list csp))
         (ecase numeric-solver
           ((:auto :ipopt)
            (unless (uiop:featurep :opsat-v3/ipopt)
              (error "IPOPT is not loaded!"))
            (setf consistency-checker
                  (uiop:ensure-function
                   (uiop:find-symbol* (if with-optimization
                                          :consistency-checker-with-optimizer
                                          :consistency-checker)
                                      :opsat-v3/subsolvers/ipopt/all)))))))
      ;; Temporal network solvers verify the consistency/controllability of
      ;; temporal constraints over real-valued event variables.
      (temporal-network-solver
       (unless (continuous-variables-only-in-temporal-constraints csp)
         (error "A temporal network solver has been specified, but there ~
                 exist continuous variables in non-temporal constraints. ~
                 Currently, that means no other subsolver can be run to ~
                 assign them."))
       (ecase temporal-network-solver
         (:stn-consistency
          (setf consistency-checker
                (alexandria:curry
                 (alexandria:curry
                  (uiop:ensure-function
                   (uiop:find-symbol*
                    :consistency-checker
                    :opsat-v3/subsolvers/temporal-networks/stn))
                  (tn:make-simple-temporal-network :opsat-v3/subsolver-network))
                 (tn:make-simple-temporal-network :opsat-v3/prev-network))))
         (:stnu-strong-controllability
          (setf consistency-checker
                (uiop:ensure-function
                 (uiop:find-symbol*
                  :strong-controllability-checker
                  :opsat-v3/subsolvers/temporal-networks/stnu))))
         (:stnu-dynamic-controllability
          (setf consistency-checker
                (uiop:ensure-function
                 (uiop:find-symbol*
                  :dynamic-controllability-checker
                  :opsat-v3/subsolvers/temporal-networks/stnu))))
         (:pstn-cc-strong-controllability
          (setf consistency-checker
                (uiop:ensure-function
                 (uiop:find-symbol*
                  :cc-strong-controllability-checker
                  :opsat-v3/subsolvers/temporal-networks/pstn))))
         (:pstn-cc-dynamic-controllability
          (setf consistency-checker
                (uiop:ensure-function
                 (uiop:find-symbol*
                  :cc-dynamic-controllability-checker
                  :opsat-v3/subsolvers/temporal-networks/pstn)))))))

    ;; Wrap the consistency checker in a second-level search tree if output
    ;; variables have been specified. See the above documentation for the
    ;; rationale, and how the top-level search should handle the result of
    ;; this second-level search acting as a consistency check for the top level.
    (when output-variables
      (let ((orig-consistency-checker consistency-checker)
            (searcher-fn (if with-optimization
                             #'searcher-optimal-solution
                             #'searcher-next-solution)))
        (setf consistency-checker
              (lambda (ss)
                (let* ((ss-copy (copy-state-space ss))
                       (new-search-tree
                        (make-searcher-from-options
                         (make-instance 'branch-and-bound)
                         ss-copy
                         :consistency-checker orig-consistency-checker))
                       (result-ss (funcall searcher-fn new-search-tree)))
                  (when result-ss
                    (values t result-ss)))))))

    (values consistency-checker with-optimization)))
