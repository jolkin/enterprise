;;;; Copyright (c) 2012 Massachusetts Institute of Technology

;;;; This software may not be redistributed, and can only be retained and used
;;;; with the explicit written consent of the author, subject to the following
;;;; conditions:

;;;; The above copyright notice and this permission notice shall be included in
;;;; all copies or substantial portions of the Software.

;;;; This software may only be used for non-commercial, non-profit, research
;;;; activities.

;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESSED
;;;; OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;;; DEALINGS IN THE SOFTWARE.

;;;; Authors:
;;;;   Steve Levine (sjlevine@mit.edu)

(in-package #:cl-user)

(uiop:define-package #:pike
    (:use
     #:cl
     #:cl-user
     #:iterate)

  ;; Import selected symbols from TPN
  (:import-from :tpn
   :do-events
   :do-constraints
   :do-decision-variables)

  (:import-from :odo)

  (:import-from :alexandria
   :hash-table-keys
                :hash-table-values
                :set-equal)

  (:export
   ;; API
   ;; Main API (should probably be cleaned up a bit, some of these are exported to make testing easier)
   :pike-session
   :pike-options
   :create-pike-session
   :pike-compile
   :pike-execute
   :pike-execution-context
   :pike-constraint-knowledge-base
   :pike-plant-model
   :pike-register-hook
   :pike-time-fn
   :decision-variable
   :executed-time
   :execution-context
   :execution-context-status
   :pike-causal-link-sets
   :assignment->commit-time
   :event->executed-time
   :assignment
   :make-environment-from-assignments
   :environment-union
   :print-environment
   :find-event
   :find-variable-assignment
   :producer-events
   :parse-state-condition
   :read-file-parsing-parenthesis
   :make-state-space-bits
   :pike-add-variable!
   :negative?
   :run-pike-with-sim
   :run-pike-with-sim-dt

   ;; Variable stuff
   :decision-variable-values
   :decision-variable-name
   :uncontrollable?
   :assignment-variable
   :assignment-value

   ;; Lower-level API (exposed mainly for technical work - like benchmarking)
   :compute-labeled-apsp
   :extract-causal-links
   :process-constraints
   :can-execution-succeed?
   :check-if-solutions-exist
   :execute-cycle
   :could-add-conflict-environments-and-commit-to-environment?
   :get-conflict-environments-needed-to-execute-event
   :execute-event
   :commit-to-environment
   :add-conflict-environment
   :prune-events-that-wont-be-executed
   :prune-execution-windows
   :propagate-execution-time
   :compute-conditional-probability-of-correctness
   :compute-conditional-marginal-probability-of-uncontrollable-choice
   :update-with-constraint!

   ;; State Space
   :pike-state-space
   :state-space-bits-variables


   ;; BDDs
   :create-bdd-manager
   :make-bdd-encoder
   :bdd-encoder-initialize
   :bdd-and
   :bdd-or
   :constraint->bdd
   :bdd-to-dot-stream
   :bdd-count-children
   :bdd-to-dot-stream
   :bdd-encoder-get-variable-constraints-bdd
   :get-bdd-node
   :get-bdd-terminal
   :bdd-set-weights
   :bdd-set-ΣΠ-variables
   :bdd-variable-order-heuristic-force
   :constraint-knowledge-base-constraints
   :get-all-nodes-from-bm
   :child-low
   :child-high
   :id
   :bdd-node-terminal?
   :bdd-node-variable

   ;; Disturbances and simulation
   :disturbance
   :trigger
   :delete-predicates
   :commits
   :sim-get-time-fn
   :sim-get-execution-cycle-tick-fn
   :sim-get-dispatch-fn
   :sim-get-event-executed-fn
   :sim-cleanup
   :simulator-dt
   :make-disturbances
   :setup-disturbance-trigger
   :setup-disturbance-conditions

   ;; Constraints
   :constraint
   :assignment-constraint
   :constant-constraint
   :conjunction-constraint
   :disjunction-constraint
   :negation-constraint
   :implication-constraint
   :equivalence-constraint
   :conflict-constraint
   :assignment-constraint-assignment
   :constant-constraint-constant
   :conjunction-constraint-conjuncts
   :disjunction-constraint-disjuncts
   :negation-constraint-expression
   :implication-constraint-implicant
   :implication-constraint-consequent
   :equivalence-constraint-lhs
   :equivalence-constraint-rhs
   :conflict-constraint-expressions
   :simplify-constraint!
   :make-pike-constraint
   :setup-variable-constraints
   :hash-constraint
   :equal-constraints
   :encode-constraint!
   :get-solution-size
   :get-variables-from-constraint

   ;; Constraints -> SAT
   :encode-constraints-as-sat-cnf
   :write-dimacs-cnf-file
   :write-dimacs-cnf-to-stream
   :write-dimacs-cnf-variable-mapping-file
   :write-dimacs-cnf-variable-mapping-to-stream

   ;; Analysis
   :print-execution-log
   :print-constraints
   :print-solutions
   :print-conflicts
   :get-number-of-solutions
   :print-number-of-solutions
   :print-nogoods
   :print-variables-and-domains
   :print-labels-for-each-constraint
   :print-apsp-entry
   :find-event
   :find-variable
   :find-variable-assignment
   :diagnose-why-no-solutions

   ;; Bayesian Networks
   :bayesian-network
   :bayesian-network-variables
   :conditional-probability-tables
   :conditional-probability-table
   :cpt-variable
   :cpt-parents
   :cpt-entries
   :influence-diagram
   :influence-diagram-decision-variables
   :influence-diagram-stochastic-variables
   :influence-diagram-information-arcs

   ;; Odo Work (can also be cleaned up)
   ;; p2o
   :pike-var->odo-var
   :add-pike-vars-to-odo-ss
   :is-pike-var-in-odo-csp
   :get-pike-var-from-odo-csp
   :pike-constraint->odo-constraint
   :add-pike-constraint-to-odo-csp
   :pike-to-odo
   :pike-bdd-node->odo-bdd-node
   :pike-bdd->odo-bdd
   :assignment->odo-constraint
   :literal->odo-constraint

   ;; o2p
   :odo-var->pike-var
   :odo-ss->pike-ss
   :odo-constraint->pike-constraint
   :solution->constraint
   :variable-not-found-error
   :odo-csp->pike-ss-and-constraints
   :odo-csp->pike-bdd
   :odo-bn->pike-bn
   :odo-cpt->pike-cpt
   :odo-id->pike-id
   :odo-cc->pike-cc
   :odo->pike

   :bdd-node
   ))
