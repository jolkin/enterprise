(uiop:define-package #:opsat-v3/search/defs
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/search/tree
          #:opsat-v3/state-space/defs
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/odo/csp-view)
  (:import-from #:odo))

(in-package #:opsat-v3/search/defs)

(setup-logger)

(defsection @opsat-v3/search/defs
    (:title "Base search functions and structures")
  (search-options class)
  (options/split-on-constraints-p (accessor search-options)))

(defsection @opsat-v3-dev/search/defs
    (:title "Base search functions and structures")
  "This section describes the basic functionality that all searchers must
implement."
  (searcher-next-solution generic-function)
  (searcher-optimal-solution generic-function)
  (increment-num-nodes-expanded! generic-function)

  (searcher-base class)
  (searcher/output-variables-provided structure-accessor)
  (searcher/output-variable-flags structure-accessor)
  (searcher/split-on-constraints-p structure-accessor)
  (searcher/consistency-check-with-optimization structure-accessor)
  (searcher/consistent-check-callback structure-accessor)
  (searcher/model-modification-callback structure-accessor)
  (searcher/num-nodes-expanded structure-accessor)

  (make-searcher-from-options generic-function)

  (call-consistency-check-cb function)
  (call-model-modification-cb function)
  (state-space-is-dirty function))

(defclass search-options ()
  ((split-on-constraints-p
    :initform t
    :initarg :split-on-constraints-p
    :accessor options/split-on-constraints-p
    :documentation "If true the searcher is allowed to split on constraints as
well as variables."))
  (:documentation "Base class for search method options."))

(defgeneric make-searcher-from-options
    (options
     root-item
     &key
       output-variable-indices
       consistency-check-with-optimization
       consistency-checker
       model-modification-callback)
  (:documentation "Make an instance of `SEARCHER-BASE` from the provided search
options. The implementations *must* copy any needed information from `OPTIONS`
so that the user can modify it without affecting the search."))

(defstruct (searcher-base (:conc-name searcher/))
  "The base structure that searchers should inherit from."
  (output-variables-provided
   nil
   :type boolean
   :read-only t)
  (output-variable-flags
   nil
   :type bit-vector
   :read-only t)
  (split-on-constraints-p
   t
   :type boolean)
  (consistency-check-with-optimization
   nil
   :type boolean
   :read-only t)
  (consistent-check-callback
   (constantly t)
   :type function
   :read-only t)
  (model-modification-callback
   (constantly t)
   :type function
   :read-only t)
  (num-nodes-expanded
   0
   :type number))

(defgeneric searcher-next-solution (searcher)
  (:documentation "Returns the next solution as defined by SEARCHER's search
order."))

(defgeneric searcher-optimal-solution (searcher &key solution-callback)
  (:documentation "Returns the optimal solution by SEARCHER."))

(defgeneric increment-num-nodes-expanded! (searcher)
  (:documentation "Increments the number of nodes expanded in the searcher
base."))

(defun call-consistency-check-cb (searcher csp)
  "Run the consistency checker callback function on the search candidate.
   The callback would have been stored in the searcher during initialization,
   and the search candidate should be presented as a CSP view. Return T/NIL
   according to the candidate's consistency, and optionally return an
   objective value if the checker computed one.

   If the candidate is found to be inconsistent, and a conflict is returned,
   then the conflict's resolution should be added as a constraint to the
   canonicalized original problem.

   Otherwise, when the candidate is consistent, then we may need to record
   some information from the checker before returning:
     a) Continuous variables may only be assigned by a subsolver, and never
        during search. So if any of them are designated for output, then we
        are responsible for pulling them out of the checker's state space
        (which is where the subsolver would have assigned them) into the
        current candidate's.
     b) If the checker is also trying to find an optimal assignment to the
        remaining variables (because some of them are in the objective
        function's scope), then, the objective calculated by the checker
        should be recorded as the value for the currrent candidate.
     c) If the checker results in a change in the objective value of the
        state space, due to, e.g. new relaxation added, the new objective
        should be recorded as the value for the current candidate."

  (log-debug "Calling consistency checker.")
  ;; NOTE: Yuening: The function does not return `NEW-STATE-SPACE`. Hence,
  ;; when consistency checker is a temporal network solver, the original
  ;; `CSP` input has a potential side effect during consistency checking of
  ;; modified annotations, including :relaxation and :risk-allocation, so
  ;; that the information is accessible to the user. As a result,
  ;; `NEW-STATE-SPACE` is the same instance as `CSP`. Does it make sense for
  ;; this function to return a new state space in the future? The caller
  ;; searcher would then check if obj value has changed, if so, requeue it.
  (let* ((objective-function (state-space/compiled-objective-function csp))
         (orig-objective-value (funcall objective-function csp)))
    (multiple-value-bind (consistent-p new-state-space conflict)
        (funcall (searcher/consistent-check-callback searcher) csp)
      (if (not consistent-p)
          (progn
            (when conflict
              ;; Add the conflict's resolution to the canonical original CSP as a
              ;; constraint. Currently, we only support conflicts from the temporal
              ;; network subsolver. Furthermore, we support hybrid conflicts,
              ;; meaning they must be expressed in terms of the boolean variable
              ;; assignments that led to the negative cycle, and the negative cycles
              ;;(break "hit conflict")
              (let ((disjuncts nil))
                (loop :for c :in conflict
                      :do (assert (or (and (odo:variable-p c)
                                           (odo:boolean-domain-p c)
                                           (odo:assigned-p c))
                                      (listp c)))
                          ;;(break "check ~S" c)
                          (cond
                            ((odo:variable-p c)
                             (if (eql (odo:assigned-value c) t)
                                 (push (odo:not c) disjuncts)
                                 (push c disjuncts)))
                            ((listp c)
                             ;; A list of constraints, add a proxy boolean variable
                             ;; for suspending the conflict
                             (when (some #'(lambda (x)
                                             (if (eql (second x) :LB)
                                                 (odo:annotation (first x) :lb-relaxable-p)
                                                 (odo:annotation (first x) :ub-relaxable-p)))
                                         c)
                               (let ((proxy-bool (odo:make-boolean-variable
                                                  :name (gensym "CONFLICT")
                                                  :annotations (list :conflict c))))
                                 ;;(break "adding proxy bool")
                                 (odo:state-space-add!
                                  (make-csp-view-from-state
                                   csp :default-view-type :canonical)
                                  proxy-bool)
                                 (push proxy-bool disjuncts))))))
                (odo:add-constraint!
                 (make-csp-view-from-state csp :default-view-type :canonical)
                 (odo:make-constraint (apply #'odo:or disjuncts)
                                      :annotation (list :conflict-res t)))))
            (values nil nil))
          (progn
            (when (searcher/output-variables-provided searcher)
              ;; Assign continuous output variables.
              (dotimes (i (length (searcher/output-variable-flags searcher)))
                (unless (zerop (aref (searcher/output-variable-flags searcher) i))
                  (let ((var (state-space/get-variable csp i)))
                    (unless (or (odo:assigned-p var)
                                (odo:discrete-domain-p var))
                      (when (odo:assigned-p (state-space/get-variable new-state-space i))
                        ;; NOTE: Consistency checker may be calling temporal subsolver,
                        ;; which means new-state-space may have unassigned output variables
                        (assert!
                         var := (odo:assigned-value
                                 (state-space/get-variable new-state-space i))))))))
              ;; If new-state-space has relaxation annotation, add to csp
              (when (getf (state-space/annotations new-state-space) :relaxation)
                  (setf (getf (state-space/annotations csp) :relaxation)
                        (getf (state-space/annotations new-state-space) :relaxation))))
            (let* ((objective-value (funcall objective-function new-state-space)))
              (if (or (searcher/consistency-check-with-optimization searcher)
                      (not (= objective-value orig-objective-value)))
                  ;; Read the objective value if the checker performed optimization,
                  ;; or objective value is changed.
                  (values t objective-value)
                  (values t nil))))))))

(defun call-model-modification-cb (searcher node new-lb)
  (log-debug "New incumbent found with cost ~S: ~S"
             new-lb (search-node/item node))
  (let ((lb (ecase (state-space/objective-goal (search-node/item node))
              (:satisfy 0)
              (:minimize new-lb)
              (:maximize (if (listp new-lb)
                             (mapcar #'- new-lb)
                             (- new-lb))))))
    (funcall (searcher/model-modification-callback searcher)
             (search-node/item node) lb)))

(defun state-space-is-dirty (node)
  (prog1 (state-space/dirty-p (search-node/item node))
    (state-space/mark-as-clean! (search-node/item node))))
