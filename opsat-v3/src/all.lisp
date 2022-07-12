(uiop:define-package #:opsat-v3/all
    (:nicknames #:opsat-v3)
  (:use #:cl
        #:opsat-v3/doc
        #:opsat-v3/odo/init
        #:opsat-v3/odo/problem-spec
        #:opsat-v3/odo/csp-view
        #:opsat-v3/state-space/all
        #:opsat-v3/constraint-system/all
        #:opsat-v3/propagation/all
        #:opsat-v3/conditions
        #:opsat-v3/subsolvers/all
        #:opsat-v3/search/all
        #:iterate
        #:alexandria
        #:anaphora)
  (:shadowing-import-from #:opsat-v3/state-space/all
                          #:copy-state-space)
  (:import-from #:odo)
  (:shadow #:median))

(in-package #:opsat-v3/all)

(defsection @opsat-v3 (:title "OPSAT-V3"
                       :export-children t)
  "OpSAT consists of three major components: a state space, a searcher, and a
constraint system.

The state space is responsible for maintaining the variables involved in the
problem and their current domains at every node of the search tree. The state
space implementation and OpSAT specific functions are currently not exposed
directly to the user, so see the dev docs if you want more information. Any time
the caller of OpSAT is given a reference to something containing a state space,
it is wrapped in a way that makes it respond to Odo's querying functions.

The searcher operates on the state space for a given node on the search tree and
is responsible for generating new nodes and state spaces to be placed on the
tree. Currently, the searcher is specified through arguments to
`MAKE-CSP-SOLVER` so see that function for more details on the available
searchers and how to configure them.

The constraint system is responsible for performing logical inferences on state
spaces and checking for/signalling infeasability. When instantiating a solver,
the caller must describe the constraint system. See the
`@OPSAT-V3/CONSTRAINT-SYSTEM` section for details on describing constraint
systems."
  (*itc-propagating-constraint-system-description* variable)
  (*temporal-network-solving-constraint-system-description* variable)
  (*default-constraint-system-description* variable)
  (make-csp-solver function)
  (next-solution function)
  (optimal-solution function)
  (@opsat-v3/search section)
  (@opsat-v3/constraint-system section))

(defsection @opsat-v3-dev (:title "OPSAT-V3 Dev")
  "To be written"
  (@opsat-v3-dev/state-space section)
  (@opsat-v3-dev/propagation/all section)
  (@opsat-v3-dev/search section))

(defsection @opsat-v3-manual (:title "OPSAT-V3")
  "This is the manual for OPSAT-V3 - the Optimal SATisfiability solver.

OPSAT-V3 is a complete CSP solver. It takes an Odo described CSP as input
and outputs solutions to the CSP in a manner consistent with the
options given to it.

The `@OPSAT-V3` section describes the publicly export symbols.

The developer documentation is in the `@OPSAT-V3-DEV` section."
  (@opsat-v3 section)
  (@opsat-v3-dev section))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; DATA STRUCTURES USED BY SOLVER API
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *itc-propagating-constraint-system-description*
        (make-instance 'simple-propagation
                       :use-itc-propagator-p t)
  "A `SIMPLE-PROPAGATION` object that specifies ITC (v1) is to be used as
a propagator.")

(defvar *temporal-network-solving-constraint-system-description*
        (make-instance 'simple-propagation
                       :use-itc-propagator-p nil
                       :use-temporal-network-solver-p t)
  "A `SIMPLE-PROPAGATION` object that specifies temporal constraints are to
be delegated to a subsolver in the consistency checker, rather than handled
via propagation.")

(defvar *default-constraint-system-description*
        *itc-propagating-constraint-system-description*
  "An object describing the default constraint system (propagating) behavior
to use in new CSP solvers. This may change on any version bump.")

(defvar *default-numeric-solver* :auto
  "The numeric solver to use by default.")

(defstruct (csp-solver (:conc-name csp-solver/)
                       (:constructor %make-csp-solver)
                       (:copier nil))
  search-method
  search-tree)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; HELPER FUNCTIONS FOR MAKE-CSP-SOLVER
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun resolve-search-method (search-method search-method-initargs)
  "Given a `SEARCH-METHOD`, resolve it to an instance of SEARCH-OPTIONS.

If SEARCH-METHOD is already an instance of SEARCH-OPTIONS, return it.

If SEARCH-METHOD is a keyword, find a symbol with the same name in the
OPSAT-V3/SEARCH/ALL package and recurses.

If SEARCH-METHOD is a symbol, apply MAKE-INSTANCE to it and
SEARCH-METHOD-INITARGS."
  (cond
    ((keywordp search-method)
     (resolve-search-method
      (uiop:find-symbol* search-method :opsat-v3/search/all)
      search-method-initargs))

    ((symbolp search-method)
     (apply #'make-instance search-method search-method-initargs))

    ((typep search-method 'search-options)
     search-method)

    (t
     (error "Unknown search method: ~S" search-method))))

(defun ensure-variable-name (csp obj)
  (let ((var-p (odo:variable-p obj)))
    (cond
      ((and var-p
            (eql obj
                 (odo:state-space-get csp (odo:name obj) nil)))
       (odo:name obj))
      (var-p
       (error "This variable does not exist in the CSP."))
      (t
       obj))))

(defun make-state-space-and-propagate (odo-csp bounding-function
                                       constraint-system-desc)
  (handler-case
      (let ((ss (init-constraint-system-from-odo odo-csp bounding-function
                                                 constraint-system-desc)))
        (propagate! ss))
    (domain-wipeout () (values nil t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; PUBLIC SOLVER API
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun make-csp-solver (odo-csp
                        &key
                          (output-variables)
                          (search-method :branch-and-bound)
                          (search-method-initargs)
                          (bounding-function)
                          (constraint-system-description
                           *default-constraint-system-description*)
                          (numeric-solver
                           *default-numeric-solver*
                           numeric-solver-supplied-p)
                          (temporal-network-solver
                           nil
                           temporal-network-solver-supplied-p)
                          (model-modification-callback))
  "Return a CSP solver for the given `ODO-CSP`.

If `OUTPUT-VARIABLES` is non-`NIL`, it specifies which variables are to be
assigned in the solutions. All other variables will not be explicitly
unassigned. (However, it may be the case that they become implicitly assigned
via propagation that tightens their domains to a single value.) Thus, a
returned solution will be a partial assignment that can be extended to at
least one full assignment. `OUTPUT-VARIABLES` must be a list of either
variables in the CSP or variable names. When provided, optimality is
guaranteed only if they form a superset of the objective function's scope,
i.e., assigning them completely determines the objective value.

`SEARCH-METHOD` must be either a `SEARCH-OPTIONS` object as defined in
section `@OPSAT-V3/SEARCH` or a symbol naming one of those classes. If it is
a symbol, then the options object is instantiated with `MAKE-INSTANCE`, with
the contents of the `SEARCH-METHOD-INITARGS` as the initargs. If the symbol
is a keyword, then the class is searched for within the opsat-v3 project. The
available keywords are `:BRANCH-AND-BOUND` (default), `:DEPTH-FIRST`, and
`:A-STAR`.

If `BOUNDING-FUNCTION` is supplied, it must take an Odo CSP object that is
partially assigned and return a bound on the objective value for any full
solution within that CSP. If it is not supplied and `ODO-CSP` has an
annotation for `:BOUNDING-FUNCTION`, the value of that annotation is used as
the bounding function. Otherwise, it is assumed that the bound can also be
calculated from `ODO-CSP`'s objective function.

`NUMERIC-SOLVER` should be given as a keyword that specifies a subsolver than
can reason over continous variables (i.e., real and not integer). If the CSP
has continuous variables, such a subsolver will be used to assign these
variables. (Or, when `OUTPUT-VARIABLES` is specified and does not contain all
the continuous variables, the subsolver should check that a full assignment
exists.) When `NUMERIC-SOLVER` is set to `:AUTO` (the default),
`MAKE-CSP-SOLVER` decides which subsolver(s) to use, if needed. Currently,
the only subsolver available is Ipopt, which can also be invoked via `:IPOPT`.

`TEMPORAL-NETWORK-SOLVER` can also be given as a keyword that specifies a
type of scheduling problem. If the CSP has temporal constraints, such a
solver can be used to verify consistency or controllability of the network
formed by those constraints, as well as to assign event variables attached to
them. The allowed options for this argument are `:STN-CONSISTENCY`,
`:STNU-STRONG-CONTROLLABILITY`, and `:STNU-DYNAMIC-CONTROLLABILITY`.

When a temporal network subsolver is used, the following conditions need to
be met:

a) The event variables of the temporal network must have continuous real
   domains. This is a necessary assumption for the correctness of the
   consistency/controllability algorithms. If `TEMPORAL-NETWORK-SOLVER` is
   specified, and any temporal constraints involve integer variables,
   `MAKE-CSP-SOLVER` will return an error.

b) The ITC propagator should not be used during the search process. Even
   though it may be theoretically possible to run both the propagator and a
   subsolver simultaneously or side-by-side, the prospect raises a few
   questions yet unresolved:

   1. The use case or need for running both is not yet clear. Certainly,
      their results would never contradict each other. And verification via
      propagator would seem to preclude the need to verify again during
      consistency checking (when the subsolver would be run). However, it is
      the case that by definition, consistency checkers can return
      assignments (or policies), whereas propagators don't, conventionally.
      More thought is needed on this front.

   2. If both were to run, it would seem advantageous to share data
      structures between them, so as to avoid repeating work.

  To avoid using the ITC propagator, the right parameters need to be set in
  the `CONSTRAINT-SYSTEM-DESCRIPTION` argument. Currently, this is a
  `SIMPLE-PROPAGATION` object with slots `USE-ITC-PROPAGATOR-P` and
  `USE-TEMPORAL-NETWORK-SOLVER-P`. The former needs to be set to `NIL` and
  the latter `T`. If `TEMPORAL-NETWORK-SOLVER` is provided, `MAKE-CSP-SOLVER`
  will check that these flags are set properly.

For now, numeric solvers and temporal network solvers cannot be used
together, i.e., only one or the other may be specified. Furthermore, this
implies that when a temporal network solver is used, continuous variables in
the CSP can only be attached to temporal constraints. (There would be no
separate numeric solver mechanism to enforce non-temporal constraints over
those variables.)

If `MODEL-MODIFICATION-CALLBACK` is provided, it must be a function that
takes two arguments. It will be called every time the searcher has a new
solution (before it is returned from `NEXT-SOLUTION`). It is used to
potentially augment the problem definition based on choices that have been
made by the solver. The first argument is an Odo view of the solution that
can be modified *in place*. The second argument is the value of the objective
function for the given solution. If the problem is modified while in this
callback, it is requeued and the search proceeds. The return value of the
callback is currently ignored."

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; SANITY CHECKS
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

  ;; Check for the presence of uncontrollable variables, which can only be
  ;; temporal events.
  (iter (for var in (odo:state-space-list odo-csp))
        (typecase (odo:type var)
          (odo:controllable-variable
           (next-iteration))
          (odo:uncontrollable-variable
           ;; TODO: need a more specific check that the variable is the
           ;; end event of a single contingent temporal constraint.
           (unless (odo:real-domain-p var t)
             (error "OpSAT does not support uncontrollable variable ~a." var)))
          (otherwise
           (error "OpSAT does not recognize type of variable ~a." var))))

  ;; Make sure the parameters of constraint-system-description are consistent.
  (when (and (simple-propagation/use-itc-propagator-p
              constraint-system-description)
             (simple-propagation/use-temporal-network-solver-p
              constraint-system-description))
    (error "`USE-ITC-PROPAGATOR-P` and `USE-TEMPORAL-NETWORK-SOLVER-P` in ~
            `CONSTRAINT-SYSTEM-DESCRIPTION` cannot both be true."))

  ;; Make sure only one type of subsolver is specified.
  (when (and numeric-solver-supplied-p
             temporal-network-solver-supplied-p)
    (error "Only one of numeric-solver and temporal-network-solver may be ~
            specified."))

  ;; If a temporal network subsolver is to be used, make sure parameters
  ;; have been set correctly for make-final-consistency-checker.
  (when temporal-network-solver-supplied-p
    (setf numeric-solver nil)
    (unless (and (not (simple-propagation/use-itc-propagator-p
                       constraint-system-description))
                 (simple-propagation/use-temporal-network-solver-p
                  constraint-system-description))
      (error "CONSTRAINT-SYSTEM-DESCRIPTION's slots are not set correctly ~
              for running a temporal network solver.")))

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; ACTUAL SETUP OF CSP SOLVER
  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

  ;; Normalize the output-variables parameter into a list of variable names.
  (setf output-variables (mapcar (curry #'ensure-variable-name odo-csp)
                                 output-variables))

  ;; Normalize the search-method parameter into a search-options object.
  (setf search-method (resolve-search-method
                       search-method search-method-initargs))

  ;; Make a state-space object from the Odo CSP, and do an initial
  ;; propagation. Exit with an empty csp-solver if propagation fails.
  (multiple-value-bind (ss wipeout-p)
      (make-state-space-and-propagate odo-csp bounding-function
                                      constraint-system-description)
    (when wipeout-p
      (return-from make-csp-solver
                   (%make-csp-solver :search-method search-method)))

    ;; Create the consistency-checker function to handle variables not
    ;; assigned during the primary search, e.g., continous (real) variables,
    ;; or discrete variables outside of the output variables.
    (multiple-value-bind (consistency-checker with-optimization)
        (make-final-consistency-checker odo-csp
                                        output-variables
                                        numeric-solver
                                        temporal-network-solver)
      ;; TODO: May need to add inconsistency callback.

      ;; Normalize the model-modification-callback function to accept a
      ;; raw state space (not encapsulated as a csp-view).
      (if model-modification-callback
          (setf model-modification-callback
                (let ((orig-cb model-modification-callback))
                  (lambda (ss bound)
                    (funcall orig-cb (make-csp-view-from-state ss) bound))))
          (setf model-modification-callback (constantly t)))

      ;; Now we're ready to create the CSP solver.
      (%make-csp-solver
       :search-method search-method
       :search-tree
       (make-searcher-from-options
        search-method
        ss
        :output-variable-indices
        (mapcar (lambda (x)
                  (gethash x (problem-spec/var-map
                              (state-space/problem-spec ss))))
                output-variables)
        :consistency-check-with-optimization with-optimization
        :consistency-checker consistency-checker
        :model-modification-callback model-modification-callback)))))

(defun next-solution (csp-solver)
  "Return the next solution produced by the solver under the given search
method."
  (let ((search-tree (csp-solver/search-tree csp-solver)))
    (if search-tree
        (let ((sol (searcher-next-solution search-tree)))
          (if sol
              (values (make-csp-view-from-state sol) t)
              (values nil nil)))
        (values nil t))))

(defun optimal-solution (csp-solver &key solution-callback)
  "Returns a single optimal solution. Can be extremely expensive depending on
the chosen search strategy.

If `SOLUTION-CALLBACK` is provided, it must be a function that takes two
arguments. The first is a CSP following the Odo CSP interface. The second is
currently unused but will eventually contain metadata (see opsat-v3#38). The
callback is called every time the underlying search algorithm produces a
feasible solution on the way toward optimality."
  (let ((search-tree (csp-solver/search-tree csp-solver)))
    (aif (and (not (null search-tree))
              (searcher-optimal-solution search-tree
                                         :solution-callback solution-callback))
         (make-csp-view-from-state it)
         nil)))
