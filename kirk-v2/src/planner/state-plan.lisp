(in-package #:kirk-v2/planner)

(defun evaluate-reward-thunk (planner csp thunk)
  (declare (ignore planner))
  (cond
    ((or (functionp thunk)
         (symbolp thunk))
     (funcall thunk csp))
    ((odo:attribute-objective-function-p thunk)
     (let ((alist (odo:attribute-objective-attribute-values-alist thunk)))
       (loop
         :for (var . vals) :in alist
         :for actual-var := (odo:state-space-get csp (odo:variable-name var))
         :if (odo:assigned-p actual-var)
           :sum (alex:assoc-value vals (odo:assigned-value actual-var))
         :else
           :sum (reduce #'max vals :key #'cdr))))
    ;; ((and (consp thunk)
    ;;       (eql (car thunk) :spock-eval))
    ;;  (let* ((sub-state-plan (funcall (cdr thunk) csp))
    ;;         (external-state-plan (odo:externalize sub-state-plan :format :jsown))
    ;;         (spock-request (jsown:new-js
    ;;                          ("goalPlan" external-state-plan)))
    ;;         (spock-url (getf (planner-subplanner-urls planner) :spock)))
    ;;    (format t "~S~%" spock-url)
    ;;    (format t "~S~%" spock-request)
    ;;    (spock-evaluate-state-plan spock-request spock-url)))
    (t
     (error "Unknown reward thunk"))))


;; translates a state plan to opsat encoding



(defun apply-state-plan-objective! (csp state-plan)
  "Copy the state plan's objective (if any) onto the CSP so opsat's
optimization machinery can pick it up.

The state-plan's ``objective`` slot is populated by the JSON decoder
(see ``parse-objective`` in ``odo/src/io/jsown/decoder.lisp``) in one of
two shapes:

  * The keyword ``:MIN-TIME`` — the schema's ``minTime`` sentinel.
    Currently lowered to ``:MINIMIZE`` without a function and left with a
    TODO for resolving the plan makespan; opsat's
    ``make-compiled-objective-function`` falls through to its
    nil-objective branch in that case.
  * An ``odo:state-plan-objective`` instance — the canonical form built
    by ``odo:make-state-plan-objective``.  Its direction is translated to
    a CSP goal via ``odo:objective-goal-keyword`` and its expression is
    written to ``odo:objective-function``.
  * A legacy plist ``(:GOAL :MINIMIZE/:MAXIMIZE :FUNCTION <expression>)``
    — still accepted for backward compatibility."
  (let ((obj (odo:objective state-plan)))
    (cond
      ((null obj) nil)
      ((eq obj :min-time)
       (setf (odo:objective-goal csp) :minimize)
       ;; TODO: bind objective-function to the plan's makespan expression.
       )
      ((odo:state-plan-objective-p obj)
       (setf (odo:objective-goal csp) (odo:objective-goal-keyword obj))
       (alex:when-let ((expr (odo:objective-expression obj)))
         (setf (odo:objective-function csp) expr)))
      ((listp obj)
       (let ((goal (getf obj :goal))
             (fn (getf obj :function)))
         (when goal
           (setf (odo:objective-goal csp) goal))
         (when fn
           (setf (odo:objective-function csp) fn))))
      (t
       ;; Anything else: leave the CSP alone but warn so the user notices.
       (warn "Unrecognized state-plan objective ~S; leaving CSP at :satisfy" obj)))))

(defun state-plan-to-csp (planner state-plan)
  (values
   (aprog1 (odo:make-csp)
     (apply-state-plan-objective! it state-plan)
     (dolist (ep (odo:state-plan-value-episode-list state-plan))
       (let ((start (odo:episode-start-event ep))
             (end (odo:episode-end-event ep))
             ;; This copy probably needs to be applied to all guards??
             (guard (odo:copy (odo:annotation ep :kirk/guard)
                              :var-map-fun (lambda (old-var)
                                             (odo:state-space-get state-plan (odo:variable-name old-var))))))
         (dolist (sc (odo:episode-start-constraints ep))
           ;;(break sc)
           (annotate-event-with-resource-prod! start sc guard)
           (annotate-event-with-produces! start sc guard))
         (dolist (sc (odo:episode-end-constraints ep))
           ;;(break)
           (if (odo:annotation end :kirk/produces)
               (progn
                 ;;(break "already annotated")
                 (annotate-event-with-produces! end sc
                                                ;;nil
                                                guard
                                                )
                 (annotate-event-with-resource-prod! end sc guard))
                 ;;(break "check double annotation"))
               (progn
                 (annotate-event-with-produces! end sc guard)
                 (annotate-event-with-resource-prod! end sc guard))))))
     ;;(break "check state variables")
     (let ((start-event (odo:state-plan-start-event state-plan))
           (default (gensym)))
       (dolist (state-var (odo:state-space-list state-plan))

         (when (odo:odo-state-variable-p state-var)
           ;;(break "start event annotate")
           (let ((initial-value (odo:annotation state-var :rmpl/initial-value default)))
             (unless (eql initial-value default)

               (annotate-event-with-resource-prod! start-event
                                                   (odo:make-state-constraint
                                                    (odo:+ (odo:@ state-var odo:+current-time+)
                                                                   initial-value)))
               (annotate-event-with-produces!
                start-event
                (odo:make-state-constraint (odo:odo-equal (odo:@ state-var odo:+current-time+)
                                                          initial-value))))))))
     (dolist (obj (odo:state-space-list state-plan))
       (unless (odo:odo-state-variable-p obj)
         (odo:state-space-add! it obj)))

  ;; Then loop over all the constraints and add them
     (dolist (constraint (odo:state-plan-constraint-list state-plan))
       (odo:add-constraint! it constraint))
     ;; Then loop over all the episodes and try to add them.
     (dolist (ep (odo:state-plan-goal-episode-list state-plan))
    ;; Each episode implies a [0,inf] stc
       (let* ((conditional-p (odo:episode-conditional-p ep))
              (guard (odo:annotation ep :kirk/guard))
              (stp (odo:simple-temporal
                    (odo:episode-start-event ep)
                    (odo:episode-end-event ep)
                    :lower-bound 0))
              (stc (or (odo:episode-temporal-constraint ep)
                       (odo:make-constraint (if conditional-p
                                                (odo:-> guard stp)
                                                stp)))))
         ;; (setf (odo:annotation stc :episode-p) t
         ;;       (odo:annotation stc :episode-activity-name) (odo:episode-activity-name ep)
         ;;       (odo:annotation stc :episode-activity-args) (odo:episode-activity-args ep))
         (odo:add-constraint! it stc)
         ;;(break "check csp size pre-links")
         (let ((start-constraints (odo:episode-start-constraints ep))
               (over-all-constraints (odo:episode-over-all-constraints ep))
               (end-constraints (odo:episode-end-constraints ep))
               (guard (odo:copy (odo:annotation ep :kirk/guard)
                                :var-map-fun (lambda (old-var)
                                               (odo:state-space-get state-plan (odo:variable-name old-var))))))
           (dolist (sc start-constraints)
             (let* ((expr (odo:expression sc))
                    (scope (odo:expression-scope expr)))
               (if (every #'odo:odo-variable-p scope)
                   (odo:add-constraint! it (odo:make-constraint expr))
                   (if (not (is-magellan-constraint sc))
                       (progn
                         ;;(break "adding causal link (not rh)")
                         (construct-resource-constraint it state-plan ep :start sc guard)
                         (add-causal-links! it state-plan ep :start sc guard))
                       ())
                   )))
           (dolist (oc over-all-constraints)
             (let* ((expr (odo:expression oc))
                    (scope (odo:expression-scope expr)))
               (if (every #'odo:odo-variable-p scope)
                   (odo:add-constraint! it (odo:make-constraint expr))
                   (when (not (is-magellan-constraint oc))
                       (construct-resource-constraint it state-plan ep :all oc guard)
                       (add-causal-links! it state-plan ep :all oc guard)
                       ))))
           (dolist (sc end-constraints)
             (let* ((expr (odo:expression sc))
                    (scope (odo:expression-scope expr)))
               (if (every #'odo:odo-variable-p scope)
                   (odo:add-constraint! csp (odo:make-constraint expr))
                   ;;NOTE from Jake -- causal links doesn't support end constraints
                   ;;Right now I have this guard against non-magellan state constraints
                   ;;but if causal links aren't supposed to work at end that needs to be dealt with
                   ;;I have also replicated this behavior for over-all and start constraints
                   (when (not (is-magellan-constraint sc))
                       (construct-resource-constraint it state-plan ep :end sc guard)
                       (add-causal-links! it state-plan ep :end sc guard))

                   ))))))
     ;;(break "check csp size post-links")
     )

   state-plan))


;;Updates a csp with new additions from a state plan
;;NOTE: csp must not be empty, it must be initialized first
(defun update-csp-from-state-plan (state-plan csp original-plan)
  ;;(break "updating csp")
  (dolist (ep (odo:state-plan-value-episode-list state-plan))
    (unless (odo::get-value-episode original-plan (odo:name ep) nil)
      (let ((start (odo:episode-start-event ep))
            (end (odo:episode-end-event ep))
            ;; This copy probably needs to be applied to all guards??
            (guard (odo:copy (odo:annotation ep :kirk/guard)
                             :var-map-fun (lambda (old-var)
                                            (odo:state-space-get state-plan (odo:variable-name old-var))))))
        ;;(break "updating episode ~S" ep)
        (dolist (sc (odo:episode-start-constraints ep))
          (annotate-event-with-produces! start sc guard))
        (dolist (sc (odo:episode-end-constraints ep))
          ;;(break)
          ;;(when guard (break "~S" guard))
          ;;(break "annotating end ~S" end)
          ;;(when (odo:annotation end :kirk/produces)
          ;;  (break "check dupe annotation"))
          (annotate-event-with-produces! end sc
                                         ;;nil
                                         guard
                                         )))))
  ;;NOTE: variables should already be added to the csp
  ;;(dolist (obj (odo:state-space-list state-plan))
  ;;  (unless (odo:odo-state-variable-p obj)
      ;;(break "adding new var to state space: ~S" obj)
  ;;    (unless (odo:state-space-get full-plan (odo:name obj) nil)
  ;;      (odo:state-space-add! csp obj))))

  ;; Then loop over all the constraints and add them
  (dolist (constraint (odo:state-plan-constraint-list state-plan))
    (unless (odo:get-constraint original-plan (odo:name constraint) nil)
      (odo:add-constraint! csp constraint)))
  ;; Then loop over all the episodes and try to add them.
  (dolist (ep (odo:state-plan-goal-episode-list state-plan))
    (unless (odo::get-goal-episode original-plan (odo:name ep) nil)
      ;;(break "check ep to add")
    ;; Each episode implies a [0,inf] stc
    (let* ((conditional-p (odo:episode-conditional-p ep))
           (guard (odo:annotation ep :kirk/guard))
           (stp (odo:simple-temporal
                 (odo:episode-start-event ep)
                 (odo:episode-end-event ep)
                 :lower-bound 0))
           (stc (or (odo:episode-temporal-constraint ep)
                    (odo:make-constraint (if conditional-p
                                             (odo:-> guard stp)
                                             stp)))))
      ;; (setf (odo:annotation stc :episode-p) t
      ;;       (odo:annotation stc :episode-activity-name) (odo:episode-activity-name ep)
      ;;       (odo:annotation stc :episode-activity-args) (odo:episode-activity-args ep))
      (odo:add-constraint! csp stc)
      (let ((start-constraints (odo:episode-start-constraints ep))
            (over-all-constraints (odo:episode-over-all-constraints ep))
            (end-constraints (odo:episode-end-constraints ep))
            (guard (odo:copy (odo:annotation ep :kirk/guard)
                                 :var-map-fun (lambda (old-var)
                                                (odo:state-space-get state-plan (odo:variable-name old-var))))))
        (dolist (sc start-constraints)
          (let* ((expr (odo:expression sc))
                 (scope (odo:expression-scope expr)))
            (if (every #'odo:odo-variable-p scope)
                (odo:add-constraint! csp (odo:make-constraint expr))
                (if (not (is-magellan-constraint sc))
                    (progn
                      ;;(break "adding causal link")
                      (add-causal-links! csp state-plan ep :start sc guard))
                    ())
                )))
        (dolist (oc over-all-constraints)
          (let* ((expr (odo:expression oc))
                 (scope (odo:expression-scope expr)))
            (if (every #'odo:odo-variable-p scope)
                (odo:add-constraint! csp (odo:make-constraint expr))
                (if (not (is-magellan-constraint oc))
                    (add-causal-links! csp state-plan ep :all oc guard)
                    ()))))
        (dolist (sc end-constraints)
          (let* ((expr (odo:expression sc))
                 (scope (odo:expression-scope expr)))
            (if (every #'odo:odo-variable-p scope)
                (odo:add-constraint! csp (odo:make-constraint expr))
                ;;NOTE from Jake -- causal links doesn't support end constraints
                ;;Right now I have this guard against non-magellan state constraints
                ;;but if causal links aren't supposed to work at end that needs to be dealt with
                ;;I have also replicated this behavior for over-all and start constraints
                (if (not (is-magellan-constraint sc))
                    (add-causal-links! csp state-plan ep :end sc guard)
                    ())

                )))))))
  ;;(break "check updated CSP")

  )




;;The following function is meant to extract an annotation from a state constraint
;;to determine if it is a guard for kirk or a constraint for magellan
;;This is kind of hacked together in its current form but will be effective for
;;demos that only use kirk+magellan.
(defun is-magellan-constraint (sc)
  (let ((out (odo:annotation sc ':magellan)))
    ;;(print "mag constraint")
    ;;(print out)
    out))
