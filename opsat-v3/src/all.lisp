(uiop:define-package #:opsat-v3/all
    (:nicknames #:opsat-v3)
  (:use #:cl
        #:opsat-v3/doc
        #:opsat-v3/flatzinc
        #:opsat-v3/odo/init
        #:opsat-v3/odo/problem-spec
        #:opsat-v3/odo/csp-view
        #:opsat-v3/state-space/all
        #:opsat-v3/constraint-system/all
        #:opsat-v3/propagation/all
        #:opsat-v3/conditions
        #:opsat-v3/subsolvers/all
        #:opsat-v3/search/all
        #:opsat-v3/csp-solver
        #:opsat-v3/ordering/all
        #:iterate
        #:alexandria
        #:anaphora)
  (:import-from :odo)
  (:shadowing-import-from #:opsat-v3/state-space/all
                          #:copy-state-space)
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

  (solve-flatzinc function)
  (*itc-propagating-constraint-system-description* variable)
  (*temporal-network-solving-constraint-system-description* variable)
  (*default-constraint-system-description* variable)
  (make-csp-solver function)
  (next-solution function)
  (optimal-solution function)

  (make-state-plan-ordering-solver function)
  (next-state-plan-ordering function)

  (@opsat-v3/search section)
  (@opsat-v3/constraint-system section)
  (@opsat-v3/csp-solver section))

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


(defun solve-flatzinc (flatzinc callback &key all-solutions-p number-of-solutions free-search-p)
  "Use OpSat to solve a Flatzinc problem.

FLATZINC is a stream, string, or pathname containing the flatzinc problem to
solve.

Flatzinc solving is typically async, controlled by various options. Therefore,
CALLBACK will be called with each solution found.

If ALL-SOLUTIONS-P is non-NIL, CALLBACK is called with intermediate
solutions (if optimizing) and for every solution (if satisfying).

NUMBER-OF-SOLUTIONS is how many solutions to produce (if ALL-SOLUTIONS-P and
FLATZINC is a satisfaction problem).

If FREE-SEARCH-P is non-NIL, OpSat is free to ignore search annotations in
FLATZINC."
  (let* ((csp (odo:deserialize flatzinc :format :flatzinc :type 'odo:csp))
         (satisfy-p (eql :satisfy (odo:objective-goal csp)))
         solver
         (incumbent nil)
         (temporal-network-solver (cond
                                    ((odo:annotation csp :fzn/stnu-strong-controllability)
                                     :stnu-strong-controllability)
                                    ((odo:annotation csp :fzn/stnu-dynamic-controllability)
                                     :stnu-dynamic-controllability)
                                    ((odo:annotation csp :fzn/stn-consistency)
                                     :stn-consistency)
                                    ((odo:annotation csp :fzn/pstn-cc-strong-controllability)
                                     :pstn-cc-strong-controllability)
                                    ((odo:annotation csp :fzn/pstn-cc-dynamic-controllability)
                                     :pstn-cc-dynamic-controllability)))
         (constraint-system-description (if temporal-network-solver
                                            *temporal-network-solving-constraint-system-description*
                                            *default-constraint-system-description*)))
    (when (and (odo:annotation csp :fzn/seq-search)
               (not free-search-p))
      (setf (odo:annotation csp :opsat/split-function) (compute-priority-and-split-rules csp)))
    (setf solver (if temporal-network-solver
                     (make-csp-solver csp
                                      :search-method (if all-solutions-p :depth-first :branch-and-bound)
                                      :constraint-system-description constraint-system-description
                                      :temporal-network-solver temporal-network-solver
                                      :output-variables (extract-output-vars csp))
                     (make-csp-solver csp
                                      :search-method (if all-solutions-p :depth-first :branch-and-bound)
                                      :output-variables (extract-output-vars csp))))
    (loop
      :for solution := (next-solution solver)
      :for num-solutions :upfrom 0
      :while solution
      :when (or all-solutions-p satisfy-p)
        :do (funcall callback solution)
      :else
        :do (setf incumbent solution)
      :end
      :when (and satisfy-p
                 (not (null number-of-solutions))
                 (= num-solutions number-of-solutions))
        :do (return))
    (when incumbent
      (unless (or all-solutions-p satisfy-p)
        (funcall callback incumbent)))))
