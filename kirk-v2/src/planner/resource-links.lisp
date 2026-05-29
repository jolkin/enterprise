(in-package #:kirk-v2/planner)

(defstruct resource-req
  (guard nil)
  variable
  relation
  value)

(defun extract-resource-constraint-requirement (expr &optional parent-guard)
  "
  Given an odo expression that represents a resource requirement, we extract the relevant
  requirement information. If this expression represents a guarded resource requirement, we
  will extract the guard, and then recursively call this function until we find the resource requirement.

  Inputs:
  Resource constraint expression: this can be nested in guards
  Parent Guard: any parent guards associated with this constraint

  Output: Resource requirement with guard conditions, resource variable being constrained
  constraint relation, and constraint bound
"

  (let ((op (odo:operator expr)))
    (cond
      ((or (eql op 'odo:le)
           (eql op 'odo:lt)
           (eql op 'odo:ge)
           (eql op 'odo:gt)
           (eql op 'odo:+)
           )
       ;; We've hit an inequality, which means we've found the actual resource constraint
       (let* ((args (odo:application-argument-value expr 'odo:numbers))
              (variable-name (odo:operator (first args)))
              (value (first (last args))))
         (make-resource-req :variable variable-name :relation op :value value :guard parent-guard)))


      ((eql op 'odo:-)
       ;; the negative sign takes different arguments, which need to be handled here
       (let* ((variable-name (odo:operator
                              (odo:application-argument-value expr 'odo:number)))
              (value (first (last (odo:application-arguments expr)))))

         (make-resource-req :variable variable-name :relation op :value value :guard parent-guard)))
      ((eql op 'odo:->)
       ;; we have found a guard for this constraint, means we must make another recursive call
       (let ((right (odo:application-argument-value expr 'odo:right))
             (left (odo:application-argument-value expr 'odo:left)))
         (if parent-guard
             (extract-resource-constraint-requirement expr (odo:odo-and parent-guard left))
             (extract-resource-constraint-requirement expr left))))
      )))

(defun annotate-event-with-resource-prod! (event sc &optional guard)
  (let ((prod (extract-resource-constraint-requirement (odo:constraint-expression sc) guard)))
    (when prod
      (push prod (odo:annotation event :kirk/resource-prod)))))

(defun coalesce-req-guards (reqs)
  "Turn multiple guard conditions into a single expression"
  (if (> (length reqs) 1)
      (let ((guards (remove 'nil (mapcar #'req-guard reqs))))

        (if (> (length guards) 1)
            (progn
              (break "identical guards")
              (apply #'odo:odo-or guards))
             (when (length guards)
               (first guards))))
      (req-guard (first reqs))))

(defun relevant-eff (req eff)
  (eql (resource-req-variable req) (resource-req-variable eff)))

(defun construct-resource-constraint (csp state-plan ep point sc &optional guard)
  "Constructs the relevant constraints for ensuring a requirement is met by constraints.

   csp - odo CSP object
   req - resource-req struct
   req-event - event corresponding to this requirment
   eff-events - list of events with relevant resource effects

   There are 3 types of constraints required for this:
   1. constraints that turn on and off the modifier of the effects
   2. constraints that require that modifiers must come before the requirement if they are on
   3. master constraint that requires that all active modifiers meet the requirement"

  (let ((req (extract-resource-constraint-requirement (odo:constraint-expression sc) guard))
        (start-ev nil)
        (end-ev nil))
    (unless req
      (return-from construct-resource-constraint))
    ;;We need to determine which events the resource links need to point to
    ;;depending on when the constraints take effect in the episode
    (ecase point
      (:start
       (setf start-ev (odo:start-event ep))
       (setf end-ev (odo:start-event ep)))
      (:end
       (setf start-ev (odo:end-event ep))
       (setf end-ev (odo:end-event ep)))
      (:all
       (setf start-ev (odo:start-event ep))
       (setf end-ev (odo:end-event ep))))
    ;; Construct the 3 types of constraints here, each function adds the constraints to
    ;; the CSP as a side effect, so there is no returned value
    (let* (
           (eff-vars (create-modifier-constraints csp (odo:state-plan-event-list state-plan) req start-ev state-plan)))
      (create-ordering-constraints csp start-ev end-ev req eff-vars)
      (create-master-constraint csp req eff-vars))))


(defun create-modifier-constraints (csp effs-events req start-event state-plan)
  "Here we construct the modifier constraints. For algorithm details see Page 6 of Online Planning with Temporal Uncertainty and Resource (Olkin)

   csp - odo CSP object
   effs-events - list of events with relevant effects (modify resource variable)
   req - resource requirement
   start event - start event of the state plan
   state plan - input state plan
"
  (let ((out ())
        (seen ())
        (start-prev (make-hash-table))
        (ev-prev (make-hash-table)))
    (dolist (ev effs-events)
      (unless (or (member ev seen) (eql ev start-event))
        (let* ((effs (remove-if-not (alex:curry #'relevant-eff req) (odo:annotation ev :kirk/resource-prod))))
          ;;(break "check effs")
          (when (and effs (not
                           (is-disjoint-guard (resource-req-guard req)
                                              (resource-req-guard (first effs)))))
            (push ev seen)
            (let* (
                   (debug-val)
                   (eff (first effs))
                   (eff-domain (odo:range (resource-req-variable eff)))
                   (eff-trigger (odo:make-boolean-variable
                                 :annotations (list :kirk/resource-trigger t)
                                 :name
                                 (format nil "TRIGGER_~A_FROM_~A"
                                         (odo:event-name start-event)
                                         (odo:event-name ev))))
                   (eff-guard (resource-req-guard eff))
                   (eff-num (resource-req-value eff))

                   (eff-val (if (typep (odo:domain-type eff-domain) 'odo:pure-integer-domain)
                                (odo:make-integer-variable :annotations (list :kirk/resource-val t))
                                (odo:make-real-variable))))

              ;;If the partial ordering of the plan forces the effect to occur after the start event
              ;; It cannot influence the value of the resource when the requirement is checked
              ;; and we can skip it.
              (unless (is-previous-event state-plan ev start-event start-prev nil)
                (push (list eff-trigger eff-val eff ev) out)

              ;; If the partial ordering of the plan forces the effect to occur before the start event
              ;; then we do not need to add ordering constraints, as those would be redundant. We only
              ;; need to know whether or not the guard condition for the effect is satisfied, so we added
              ;; it to the list of potential modifications to be used later
              (when (is-previous-event state-plan start-event ev (make-hash-table) debug-val)
                ;;(break (odo:event-name start-event))
                (if eff-guard
                    (add-transformed-constraint csp (odo:make-constraint
                                                     (odo:-> eff-guard
                                                        (odo:equal eff-trigger t))))
                    (add-transformed-constraint csp (odo:make-constraint
                                                     (odo:equal eff-trigger t)))))
              (if eff-guard
                  (progn
                    (when debug-val
                      (break "check debug trace"))
                      (add-transformed-constraint csp
                                                  (odo:make-constraint
                                                   (odo:-> (odo:and eff-guard eff-trigger) (odo:equal eff-val eff-num))))
                      (add-transformed-constraint csp
                                                  (odo:make-constraint
                                                   (odo:-> (odo:or (odo:not eff-guard) (odo:not eff-trigger))
                                                       (odo:equal eff-val 0)))))
                  (progn
                    (add-transformed-constraint csp
                                                (odo:make-constraint
                                                 (odo:-> eff-trigger (odo:equal eff-val (resource-req-value eff)))))
                      (add-transformed-constraint csp
                                                  (odo:make-constraint
                                                   (odo:-> (odo:not eff-trigger)
                                                       (odo:equal eff-val 0))))))))))))
    out))




(defun create-ordering-constraints (csp start-event end-event req eff-vars)
  "When creating resource links, if we consider a resource to be active on a requirement, then that means
   that the corresponding event needs to occur before the requirement. For algorithm details see Page 6 of Online Planning with Temporal Uncertainty and Resource (Olkin)"
  (dolist (eff-tuple eff-vars)
    (let* ((eff-trigger (first eff-tuple))
           ;;(eff-not-trigger (odo:make-boolean-variable))
           (eff-guard (resource-req-guard (nth 2 eff-tuple)))
           (ev (first (last eff-tuple))))
      ;;(break "check ordering")
        (add-guarded-constraint csp (resource-req-guard req)
                                eff-guard
                                eff-trigger
                                (odo:simple-temporal ev start-event
                                                     :lower-bound 1d-4))
        (add-guarded-constraint csp (resource-req-guard req)
                                eff-guard
                                (odo:not eff-trigger)
                                (odo:simple-temporal end-event ev
                                                     :lower-bound 1d-9)))))

(defun create-master-constraint (csp req eff-vars)
  "Lastly, we must add the constraint that actually enforces that the resource
   constraint is maintained. For algorithm details see Page 6 of Online Planning with Temporal Uncertainty and Resource (Olkin)"
  (let* ((expr)
         (vals ())
         (coeffs ())
         ;;(neg-vars (list 0))
         ;;(pos-vars (list 0))
         (req-guard (resource-req-guard req))
         (resource-value-var (odo:make-variable (odo:range (resource-req-variable req))))
         (target-val (resource-req-value req)))
    (dolist (eff-tuple eff-vars)
      (let* ((eff-val (nth 1 eff-tuple))
             (ev (first (last eff-tuple)))
             (eff (nth 2 eff-tuple))
             (target-var (resource-req-variable req)))
        ;;(break "check relation")
        (push eff-val vals)
        (if (eql (resource-req-relation eff) 'odo:+)
            (push 1 coeffs)
            (push -1 coeffs))))

    (ecase (resource-req-relation req)
      ('odo:lt
       (add-guarded-constraint-triggerless csp req-guard
                                            (odo:linear-< coeffs vals (resource-req-value req))))
      ('odo:le
       (add-guarded-constraint-triggerless csp req-guard
                                                  (odo:linear-<= coeffs vals (resource-req-value req))))
      ('odo:gt
       (add-guarded-constraint-triggerless csp req-guard
                                                  (odo:linear-> coeffs vals (resource-req-value req))))
      ('odo:ge
       (add-guarded-constraint-triggerless csp req-guard
                                                  (odo:linear->= coeffs vals (resource-req-value req)))))))

(defun add-guarded-constraint-triggerless (csp req-guard  expr)
    "Helper function for creating guarded constraints (does not assume they have a trigger)"
  (if req-guard
      (add-transformed-constraint csp (odo:make-constraint (odo:-> req-guard expr)))
      (add-transformed-constraint csp (odo:make-constraint expr))))

(defun add-guarded-constraint (csp req-guard prod-guard trigger expr)
  "Deprecated"
  (cond
    ((and req-guard prod-guard)
     (add-transformed-constraint csp (odo:make-constraint
                                      (odo:-> (odo:and trigger req-guard prod-guard) expr))))
    (prod-guard
     (add-transformed-constraint csp (odo:make-constraint
                                      (odo:-> (odo:and trigger prod-guard) expr))))
    (req-guard
     (add-transformed-constraint csp (odo:make-constraint
                                      (odo:-> (odo:and trigger req-guard) expr))))
    ((not (or req-guard prod-guard))
     (add-transformed-constraint csp (odo:make-constraint (odo:-> trigger expr))))))

(defun add-transformed-constraint (csp constraint)
  "Helper function to tag which constraints come from resource links"
  (setf (odo:annotation constraint :planner/from-resource-links) t)
  ;;(break "check constraint")
  (odo:add-constraint! csp constraint))

(defun extract-temporal-expr (expr)
  (cond
    ((eql (odo:operator expr) 'odo:simple-temporal)
     expr)
    ((eql (odo:operator expr) 'odo:->)
     (extract-temporal-expr (odo:application-argument-value expr 'odo:right)))
    ((eql (odo:operator expr) 'odo:not)
     (extract-temporal-expr (odo:application-argument-value expr 'odo:left)))
    (t nil)))

;;(defun is-previous-event (state-plan source target)
;;  nil)

(defun is-previous-event (state-plan source target seen-map debug)
  "returns true if the target is a previous event of the source
   We determine this via a search along the incoming temporal constraints
   Until we either arrive at target or start"
  (when (gethash source seen-map)
    ;;(break "hit val in seen-map")
    (return-from is-previous-event (= (gethash source seen-map) 1)))
  (when (or (eql source target) (string= (odo:event-name target) "START"))
    (when debug
      (format t "~S is previous of ~S~%" (odo:event-name target) (odo:event-name source)))
    (return-from is-previous-event t))
  (when (string= (odo:event-name source) "START")
    (when debug
      (format t "~S is not previous of ~S~%" (odo:event-name target) (odo:event-name source)))
    (return-from is-previous-event nil))
  (let ((starts ()))
    (dolist (ep (odo:goal-episode-list state-plan))
      (when (eql (odo:end-event ep) source)
        ;;(break "check ep")
        (push (extract-temporal-expr (odo:expression (odo:temporal-constraint ep))) starts)))
    (dolist (c (odo:constraint-list state-plan))
      (let ((expr (extract-temporal-expr (odo:expression c))))
        (when (and expr
                   (eql source (odo:application-argument-value expr 'odo:to)))
          ;;(not (odo:annotation (odo:application-argument-value expr 'odo:from) :rmpl/is-placeholder-event)))
          (push expr starts))))
    (when (and debug (= (length starts) 0))
      (break "no starts"))
    (dolist (expr starts)
      (let* ((next-event (odo:application-argument-value expr 'odo:from))
             (is-prev (is-previous-event state-plan next-event target seen-map debug)))
        (when debug
          (format t "~S is previous of ~S: ~S~%" (odo:event-name target) (odo:event-name next-event) is-prev))
        (when is-prev
          (setf (gethash source seen-map) 1)
          ;;(when debug
            ;;(break "check"))
          (return-from is-previous-event t)))))
  (setf (gethash source seen-map) 2)
  nil)
