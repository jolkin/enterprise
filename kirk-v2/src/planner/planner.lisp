
(in-package #:kirk-v2/planner)

(defclass planner (exec:simple-executive-pausable-planner-mixin)
  (;; Input
   (%goal
    :initarg :goal
    :reader planner-goal)
   ;; (solution-cb
   ;;  :initarg :solution-cb
   ;;  :reader planner-solution-cb)
   (%donep
    :initform nil
    :accessor planner-done-p)

   (%grounded-plans
    :initform nil
    :accessor grounded-plans)

   (%goal-state-plan
    :accessor planner-goal-state-plan)
   (%init-csp
    :reader planner-init-csp)
   (%csp-solver
    :reader planner-csp-solver)

   (%episode-true-bounds
    :initform (make-hash-table)
    :reader planner-episode-true-bounds)

   (model-modification-preamble
    :initform nil
    :accessor planner-model-modification-preamble)

   (context-id
    :accessor planner-context-id)

   (monitored-events
    :accessor get-monitored-events
    :initform nil)

   (current-world-state
    :accessor get-current-world-state
    :initform (make-hash-table))

   (planner-clock
    :accessor get-planner-clock
    :initform (mtk-executive::make-clock nil))

   (execution-horizon
    :accessor get-execution-horizon
    :initform 140)

   (current-horizon
    :accessor get-current-horizon
    :initform 1)

   (num-consistency-calls
    :accessor get-num-consistency-calls
    :initform 0)

   (last-expansion-time
    :accessor get-last-expansion-time
    :initform (get-internal-real-time))

   (mission-start
    :accessor get-mission-start
    :initform nil)

   ;; (init-csp
   ;;  :initarg :init-csp
   ;;  :reader planner-init-csp)

   ;; (current-csp
   ;;  :accessor planner-current-csp)
   ;; (frames-ht
   ;;  :initform (make-hash-table)
   ;;  :reader planner-frames-ht)

   ;; (model-modification-hooks
   ;;  :initform nil
   ;;  :accessor planner-model-modification-hooks)
   ;; (objective-functions
   ;;  :initform nil
   ;;  :accessor planner-objective-functions)
   ;; (objective-vars-with-coeffs
   ;;  :initform nil
   ;;  :accessor planner-objective-vars-with-coeffs)

   ;; (subplanner-urls
   ;;  :initform nil
   ;;  :initarg :subplanner-urls
   ;;  :accessor planner-subplanner-urls)
   ))

(defmethod make-goal-state-plan ((goal exec:state-plan-goal))
  (exec:state-plan-of goal))

(defmethod make-goal-state-plan ((goal t))
  goal)

;;(defmethod make-goal-state-plan ((goal list))
;;  (first goal))

(defmethod slot-unbound (class (planner planner) (slot-name (eql '%goal-state-plan)))
  (setf (slot-value planner slot-name)
        (make-goal-state-plan (planner-goal planner))))

(defmethod slot-unbound (class (planner planner) (slot-name (eql '%init-csp)))
  (setf (slot-value planner slot-name)
        (state-plan-to-csp planner (planner-goal-state-plan planner))))

(defmethod slot-unbound (class (planner planner) (slot-name (eql '%csp-solver)))
  (setf (slot-value planner slot-name)
        (opsat-v3:make-csp-solver (planner-init-csp planner)
                                  :search-method :depth-first ;;:branch-and-bound
                                  :search-method-initargs '(:split-on-constraints-p nil)
                                  :constraint-system-description opsat-v3/all:*temporal-network-solving-constraint-system-description*
                                  :temporal-network-solver :stnu-dynamic-controllability
                                  :model-modification-callback
                                  (lambda (csp cost)
                                    (format t "~S~%" cost)
                                    (model-modification-callback planner csp cost)))))


;;During online execution, waiting until some amount of the new horizon has been executed before replanning
(defun wait-for-execution (planner)
  (let* ((clock (get-planner-clock planner))
         (current-stamp (mtk-executive::clock-timestamp clock))
         (elapsed-time (mtk-executive::seconds-elapsed (get-mission-start planner) current-stamp))
         (new-horizon (+ (get-current-horizon planner) (get-execution-horizon planner)))
         (sleep-time (- new-horizon elapsed-time)))
    ;;(break "waiting for execution")
    (setf (get-current-horizon planner) new-horizon)
    (unless (< sleep-time 0)
      (mtk-executive::clock-sleep clock sleep-time))))

(defun model-modification/true-bounds (planner csp)
  ;; Loop over all episodes. If one is newly active, compute its true bounds.
  (let ((episode-iter (odo:goal-episode-iterator (planner-goal-state-plan planner))))
    (loop
      (when (odo:it-done episode-iter)
        (return))
      (let* ((episode (odo:it-next episode-iter))
             (guard (odo:annotation episode :kirk/guard)))
        (flet ((copy-var (in-var)
                 (odo:state-space-get csp (odo:variable-name in-var))))
          (declare (dynamic-extent #'copy-var))
          (let ((new-guard (unless (null guard) (odo:odo-copy guard :var-map-fun #'copy-var))))
            ;;(break "~S ~S" (odo:episode-name episode) guard)

            (when (or (null new-guard)
                      (odo:eval-expression new-guard))
              ;;              (break "HERE")
              (when (null (gethash episode (planner-episode-true-bounds planner)))
                (alex:if-let ((fun (odo:annotation episode :kirk/subplanner)))
                  (multiple-value-bind (lb ub reward from) (funcall fun episode)
                    ;;(break "TIME: ~S ~S" reward (odo:episode-name episode))
                    (setf (gethash episode (planner-episode-true-bounds planner)) (list lb ub))
                    ;; FIXME: There's a bug in opsat when canonicalizing
                    ;; constraints that require the addition of a new
                    ;; variable.
                    (let ((new-var (odo:make-boolean-variable)))
                      (odo:state-space-add! csp new-var)
                      (odo:add-constraint! csp (odo:make-constraint
                                                (odo:<->
                                                 new-guard
                                                 new-var)))
                      (odo:add-constraint! csp (odo:make-constraint
                                                (odo:->
                                                 new-var
                                                 (odo:simple-temporal (odo:episode-start-event episode)
                                                                      (odo:episode-end-event episode)
                                                                      :lower-bound lb
                                                                      :upper-bound ub))
                                                :contingent-p t))
                      ;; Reward/distance travelled (really TIME travelled).
                      (odo:add-constraint! csp (odo:make-constraint
                                                (odo:->
                                                 new-var
                                                 (odo:odo-equal
                                                  (odo:state-space-get csp `("distance" ,from))
                                                  reward))))))
                  (setf (gethash episode (planner-episode-true-bounds planner)) t))))))))))

;;This function compares the start and end event of the new event and the placeholder
;;NOTE: I may have to also check the name but... we're just doing this for now
(defun is-placeholder-replacement (ep placeholder)
  (let* ((ep-start (odo:start-event ep))
         (placeholder-start (odo:start-event placeholder))
         (ep-end (odo:end-event ep))
         (placeholder-end (odo:end-event placeholder)))
    (and
     (odo:equal-p ep-start placeholder-start)
     (odo:equal-p ep-end placeholder-end))))

(defun replace-episode (ep placeholder)
  (setf (odo:annotation placeholder :rmpl/control-program-placeholder) nil))

(defun concatenate-state-plans (original expansion placeholder)
  (dolist (ep (odo:state-plan-goal-episode-list expansion))
    (if (is-placeholder-replacement ep placeholder)
        (progn
        ;;(break "found placeholder to replace")
        (replace-episode ep placeholder))
        (odo:add-goal-episode! original ep)))
  (dolist (ep (odo:state-plan-value-episode-list expansion))
    (odo:add-value-episode! original ep)))

(defun increment-planning-horizon (state-plan &optional (extension 10))
  (let ((current-horizon (odo:planning-horizon state-plan)))
    (odo:set-horizon state-plan (+ current-horizon extension))))

(defun add-transitions-from-ep (automaton ep)
  (dolist (tr (odo:annotation ep :rmpl/control-program-outgoing-transitions))
    (rmpl/automata/odo-automata::add-transition! automaton tr))
  automaton)

;;copy updated temporal constraints from an external state plan (such as Magellan's grounded state plan)
;;to the internal state plan kirk is working with
(defun transfer-temporal-constraint (to internal-constr constr)
  (let* ((expr (odo:expression constr))
         (start (odo:argument-value expr :from))
         (end (odo:argument-value expr :to))
         (to-expr (odo:expression internal-constr))
         (to-start (odo:argument-value to-expr :from))
         (to-end (odo:argument-value to-expr :to))
         (upper (odo:argument-value expr :upper-bound))
         (lower (odo:argument-value expr :lower-bound)))
         ;;(to-ver (odo:get-constraint to (odo:name constr)))
    (format T "updating ~d, ~d to ~d, ~d ~%" (odo:argument-value to-expr :lower-bound)
            (odo:argument-value to-expr :upper-bound) lower upper)
    (odo:remove-constraint! to internal-constr)
    (odo:add-constraint! to (odo:make-constraint
                             (odo:simple-temporal start end
                                                  :upper-bound upper
                                                  :lower-bound lower)
                             :name (odo:name internal-constr) ))))



;; update the temporal constraints from the external version of the plan
(defun update-state-plan-constraints-from-grounded (internal external)
  (loop
    :with it := (odo:constraint-iterator external)
    :until (odo:it-done it)
    :for constraint := (odo:it-next it)
    :do
       ;;(let ((force-name (odo:it-next (odo:constraint-iterator internal))))
       ;;  (break (eql (odo:name constraint) (odo:name force-name)))
       ;;(format T "looking for ~S ~%" (odo:name constraint))
       (let ((constr-internal (odo:find-same-sym-constraint internal (odo:name constraint))))
         (when constr-internal
           (let* ((expr (odo:expression constr-internal))
                  (op (odo:operator expr)))
           ;;(break "checking constr")
         (when (eq op 'odo:simple-temporal)
           ;;(format T "updating ~S" (odo:name constraint))
           (transfer-temporal-constraint internal constr-internal constraint)))))))


;; Update the windows on event timings based on the grounded version of the plan
(defun update-state-plan-events-from-grounded (internal external)
  (loop
    :with it := (odo:event-iterator external)
    :until (odo:it-done it)
    :for ev := (odo:it-next it)
    :do
       ;;(let ((force-name (odo:it-next (odo:constraint-iterator internal))))
       ;;  (break (eql (odo:name constraint) (odo:name force-name)))
       (format T "looking for ~S ~%" (odo:name ev))
       (let ((ev-internal (odo:find-same-sym-event internal (odo:name ev))))
         (when ev-internal
           (let* ((dom (odo:variable-domain ev)))
             (format T "updating ~S to ~S ~%" (odo:variable-domain ev-internal) dom)
             (setf (odo:variable-domain ev-internal) dom))))))

(defun update-current-state-from-event (planner ev)
  (when (odo:annotation ev :kirk/produces)
    (let ((producers (odo:annotation ev :kirk/produces)))
      (dolist (req producers)
        (let ((var-name (req-variable-name req))
              (var-val (req-value req)))
          ;;(when var-val
          ;;  (break "non-nil val"))
          (multiple-value-bind (val exists) (gethash var-name (get-current-world-state planner))
            (when (or
                   (not exists)
                   (> (odo:min-val (odo:variable-domain ev)) (cdr val)))
              (setf (gethash var-name (get-current-world-state planner)) (cons var-val
                                                                               (odo:min-val (odo:variable-domain ev)))))))))))

;; As we observe events executing, update the timing of these events
(defun update-monitored-events (planner)
  (let* ((queued-events (get-monitored-events planner))
         (goal-state-plan (planner-goal-state-plan planner))
         (plan-events (odo:event-list goal-state-plan)))
    (dolist (ev-queued queued-events)
      (dolist (ev-plan plan-events)
        (when (string-equal (odo:event-name ev-queued) (odo:event-name ev-plan))
          (let ((exec-time (odo:min-val (odo:variable-domain ev-queued))))
            ;;(setf (odo:variable-domain ev-plan) (odo:variable-domain ev-queued))
            (update-current-state-from-event planner ev-queued)
            (setf (odo:annotation ev-plan :planner/executed) t)
            (setf (odo:annotation ev-plan :planner/execution-time) exec-time)
            (alexandria:maxf (get-current-horizon planner) exec-time)))))
            ;;(opsat-v3/state-space/vars/defs::assert!
            ;; (odo:state-space-get csp (odo:event-name ev-queued))
            ;; :=
            ;; (odo:min-val (odo:variable-domain ev-queued)))))))
    (setf (get-monitored-events planner) nil)))


;;This function iterates through the placeholder episodes of a state plan
;;to expand those episodes, replace the placeholders with the new expansions
;;and then adjust the csp accordingly
(defun expand-state-plan (state-plan csp planner)


  ;;Each placeholder, instead of storing its function name to expand with the rmpl control-programs function
  ;;now instead just stores its location directly to continue expanding from

  ;;(tn:dot-visualize
   ;;(rmpl/state-plan/state-plan::state-plan-to-stnu

  ;;  state-plan)
    ;;(rmpl/state-plan/state-plan::simplify-state-plan (odo:copy state-plan)))
  ;;                (format nil "../home/lisp/common-lisp/enterprise/kirk-v2/test/expanded-state-plan-vis-t-~d.pdf" (odo:planning-horizon state-plan))
   ;;               :format :pdf)
  (increment-planning-horizon state-plan (get-execution-horizon planner))
  (let* ((original-plan (odo:copy state-plan)))


         (dolist (ep (odo:state-plan-goal-episode-list state-plan))
           (if (odo:annotation ep :rmpl/control-program-placeholder)
               (progn
                 (setf (odo:annotation (odo:end-event ep) :rmpl/is-placeholder-event) nil)
                 (dolist (c (odo:constraint-list state-plan))
                   (let ((expr (odo:expression c)))
                     (when (eql (odo:operator expr) 'odo:simple-temporal)
                       (let ((from (odo:argument-value expr 'odo:from))
                             (to (odo:argument-value expr 'odo:to)))
                         (when (and
                                (string= (odo:name from) (odo:name (odo:start-event ep)))
                                (string= (odo:name to) (odo:name (odo:end-event ep))))
                           (odo:remove-constraint! state-plan c))))))
                 ;; For each placeholder we want to get the expansion of it and add that to the new state plan

                 (let* (

                      (expanded-automaton (odo:annotation ep :rmpl/control-program-placeholder-automaton-location))
                      (original-start-name (odo:name (odo:start-event ep)))
                      (original-end-name (odo:name (odo:end-event ep)))
                      (guards (odo:annotation ep :kirk/guard))
                      (new-start
                                  (rmpl/state-plan/state-plan::expand-state-plan-from-automata
                                   expanded-automaton state-plan
                                   (if guards (odo:arguments guards) nil)
                                   (odo:start-event ep)
                                   (odo:end-event ep)))

                      (plan-len (length (odo:state-plan-episode-list state-plan))))

                 (if (= plan-len (length (odo:state-plan-episode-list original-plan)))
                     ;;(break "no state plan change")
                     (format t "no state plan change~%")
                     (odo::remove-goal-episode state-plan (odo:name ep))
                   )

                   ))))
    ;; Now that we've replaced the placeholder episodes, we need to modify the temporal
    ;; constraints to point to the expanded events that we created
    (dolist (ep (odo:state-plan-goal-episode-list state-plan))
           (if (odo:annotation ep :rmpl/control-program-placeholder)
               (progn
               (dolist (c (odo:constraint-list state-plan))
                 (let ((expr (odo:expression c)))
                   (when (eql (odo:operator expr) 'odo:simple-temporal)
                     (let ((from (odo:argument-value expr 'odo:from))
                           (to (odo:argument-value expr 'odo:to)))
                       (when (and
                              (string= (odo:name from) (odo:name (odo:start-event ep)))
                              (string= (odo:name to) (odo:name (odo:end-event ep))))
                         (odo:remove-constraint! state-plan c)
                         (odo:add-constraint! state-plan (odo:make-constraint
                                                          (odo:simple-temporal
                                                           from
                                                           to
                                                           :lower-bound 0
                                                           )))))))))))
    ;;we want to only ensure we are adding new variables to the csp
    ;;(tn:dot-visualize
     ;;(rmpl/state-plan/state-plan::state-plan-to-stnu
     ;; state-plan)
      ;;(rmpl/state-plan/state-plan::simplify-state-plan (odo:copy state-plan)))
     ;;             (format nil "../home/lisp/common-lisp/enterprise/kirk-v2/test/expanded-state-plan-vis-t-~d.pdf" (odo:planning-horizon state-plan))
     ;;             :format :pdf)
    (when csp
      (dolist (var (odo:state-space-list (odo:state-plan-state-space state-plan)))
        (unless (odo:state-space-get original-plan (odo:name var) nil)
          (unless (odo:state-space-get csp (odo:name var) nil)
            ;;(break "adding ~S" var)
          ;;(format T "adding ~S~%" var)
          ;;(if (odo:state-variable-p var)
          ;;    (progn
          ;;      (break "adding annotation to start")
          ;;    (annotate-event-with-produces! (odo:start-event state-plan)
          ;;                                   (odo:make-state-constraint (odo:equal (odo:@ var odo:+current-time+)
          ;;
          ;;(odo:annotation var :rmpl/initial-value)))))
            (unless (odo:state-variable-p var)
              (odo:state-space-add! csp var)))))
    ;;(setf state-plan (rmpl/state-plan/state-plan::simplify-state-plan state-plan))
      (update-csp-from-state-plan state-plan csp original-plan))))




(defun model-modification/causal-links (planner csp)
  )

;;After OpSat generates a candidate solution, make changes to the solution for opsat to resolve
;; Currently, this is just expanding the plan to include the next horizon, and then sending
;; the current solution to Magellan
(defun model-modification-callback (planner csp cost)
  (declare (ignore cost))
  ;;(break "in callback")

    (let* ((solved (csp-solution-to-state-plan planner csp))
           (preamble (planner-model-modification-preamble planner))
           (copy-grounded  (grounded-plans planner))
           (new-list (list solved))
           (current-time (get-internal-real-time))
           (prev-time (get-last-expansion-time planner))
           ;;(canonical (opsat-v3::problem-spec/canonical-orig-csp
           ;;            (opsat-v3::state-space/problem-spec (odo:csp-state-space csp))))
           (time-diff (- current-time prev-time)))
      ;;(break "check plan size")
      ;;(odo::write-csp-as-mzn canonical "../home/lisp/common-lisp/enterprise/kirk-v2/test/csp.mzn")
      ;;(when (= 60 (odo:planning-horizon (planner-goal-state-plan planner)))
      ;;(break "check plan")
      (format t "Horizon ~S took ~S time~%"
              (odo:planning-horizon
               (planner-goal-state-plan planner))
              (/ (float time-diff) internal-time-units-per-second))
      (setf (get-last-expansion-time planner) current-time)
      ;;(when (> (odo:planning-horizon (planner-goal-state-plan planner)) 270)
       ;; (break "check timing"))
      ;;(odo:serialize-to-file solved
      ;;                       (format nil "../home/lisp/common-lisp/enterprise/kirk-v2/test/expanded-state-plan-~d.json" (odo:planning-horizon (planner-goal-state-plan planner))))
      ;;(tn:dot-visualize
      ;; (rmpl/state-plan/state-plan::state-plan-to-stnu

      ;;solved)
      ;; (format nil "../home/lisp/common-lisp/enterprise/kirk-v2/test/expanded-state-plan-vis-t-~d.pdf" (odo:planning-horizon (planner-goal-state-plan planner)))
       ;;:format :pdf)
      ;;(break "csp solved")
      ;; Append new solution to the list of solutions
      ;;(setf (odo:annotation solved :context-id) (planner-context-id planner))
      (when (car (grounded-plans planner))
        (setq new-list  (append copy-grounded
                                (list
                                 (odo:serialize-to-string
                                  solved)))))

      ;; IMPORTANT -- LIST OF PLANS IS OLDEST TO NEWEST
      ;; NEWEST PLAN IS LAST
      (when (planner-model-modification-preamble planner)
        ;;(break "about to send")
        (print "about to execute")
        (when preamble
          (let* ( (str-back (funcall preamble solved)))
                  ;;Magellan version
                  ;;(str-back (funcall preamble new-list))
                  ;;(as-obj (odo:deserialize-from-string str-back)))
            (print str-back)
            ;;(break "check str-back")
            ;; Update Kirk's version of the plan based off of Magellan's grounded plan
            ;;(update-state-plan-constraints-from-grounded
            ;; (planner-goal-state-plan planner) as-obj)

            (update-monitored-events planner))))

            ;;(if (car copy-grounded)
            ;;    (setf (grounded-plans planner) (append copy-grounded (list str-back)))
            ;;    (setf (grounded-plans planner) (list str-back))))))



  ;;(wait-for-execution planner)

  ;;(break "callback expansion: ~S" (mod (+ (odo:planning-horizon (planner-goal-state-plan planner)) 1) 60))
  ;;(when (= 0 (mod (+ (odo:planning-horizon (planner-goal-state-plan planner)) 1) 60))
  (unless (> (odo:planning-horizon (planner-goal-state-plan planner)) 561)
    (format t "expanding state plan from time: ~S~%" (odo:planning-horizon
                                                    (planner-goal-state-plan planner)))

     (expand-state-plan (planner-goal-state-plan planner) csp planner)
  ;;(format t "expanded state plan")

  ;;(model-modification/true-bounds planner csp)
  ;;(odo:serialize-to-file (planner-goal-state-plan planner) (asdf:system-relative-pathname :kirk-v2 "test/expanded-prob-15.json"))
  ;;(break "post-true bounds"))
  ;;(break "MOD CALLBACK ~S ~S" planner csp)
  )))

(defun make-planner-csp (planner)
  (let ((goal-state-plan (planner-goal-state-plan planner)))
    (state-plan-to-csp planner goal-state-plan)))

(defun my-test (planner)
  (make-planner-csp planner))

(defun make-planner (goal)
  (make-instance 'planner
                 :goal goal))

(defun make-episode-copy (episode var-map-fun)
  (let* ((ep (odo:odo-copy episode :var-map-fun var-map-fun))
         (tc (odo:temporal-constraint ep))
         (expr (odo:constraint-expression tc)))
    (if (eql (odo:operator expr) 'odo:->)
        (let ((new-tc (odo:make-constraint (odo:argument-value expr 'odo:right)
                                           :contingent-p (typep (odo:type tc)
                                                                'odo:contingent-constraint))))
          (odo:make-episode
           :name (odo:name ep)
           :start-event (odo:start-event ep)
           :end-event (odo:end-event ep)
           :condintional-p (odo:conditional-p ep)
           :activity-name (odo:activity-name ep)
           :activity-args (odo:activity-args ep)
           :temporal-constraint new-tc
           :start-constraints (odo:start-constraints ep)
           :over-all-constraints (odo:over-all-constraints ep)
           :end-constraints (odo:end-constraints ep)
           :annotations (odo:annotation-plist ep)))
        ep)))

(defmethod csp-solution-to-state-plan (planner sol)
  (let ((orig-state-plan (planner-goal-state-plan planner)))
    (let ((out (odo:make-state-plan))
          (active-events nil))
      (flet ((var-map-fun (var)
               (or (odo:state-space-get out (odo:variable-name var) nil)
                   (let ((csp-var (odo:state-space-get sol (odo:variable-name var) nil)))
                     (when (odo:odo-event-p var)
                       (odo:make-event :name (odo:variable-name var)
                                       :uncontrollable-p (odo:event-uncontrollable-p var)
                                       :conditional-p (odo:event-conditional-p var)
                                       :annotations (copy-list (odo:annotation-plist var))
                                       :min (odo:min-val csp-var)
                                       :max (odo:max-val csp-var))))
                                       ;; :gamma (odo:gamma var))))
                   (odo:state-space-get sol (odo:variable-name var) nil))))
        ;; Pre-compute which events belong to goal episodes and which are
        ;; active (i.e. their episode's guard is satisfied).  Events from
        ;; pruned goal episodes should not appear in the output state space.
        (let ((goal-episode-events nil))
          (dolist (ep (odo:state-plan-goal-episode-list orig-state-plan))
            (pushnew (odo:name (odo:start-event ep)) goal-episode-events)
            (pushnew (odo:name (odo:end-event ep)) goal-episode-events))
          ;; The plan start event is always active.
          (push (odo:name (odo:start-event orig-state-plan)) active-events)
          ;; Mark events from goal episodes whose guards are satisfied.
          (dolist (ep (odo:state-plan-goal-episode-list orig-state-plan))
            (let ((guard (odo:odo-copy (odo:annotation ep :kirk/guard)
                                       :var-map-fun #'var-map-fun)))
              (when (or (null guard) (odo:eval-expression guard :state-space sol))
                (pushnew (odo:name (odo:start-event ep)) active-events)
                (pushnew (odo:name (odo:end-event ep)) active-events))))
          ;; Copy over the state space, skipping events from inactive goal episodes.
          (dolist (v (odo:state-space-list orig-state-plan))
            (when (or (not (member (odo:variable-name v) goal-episode-events))
                      (member (odo:variable-name v) active-events))
              (odo:state-space-add! out (odo:odo-copy v :var-map-fun #'var-map-fun)))))
        ;; Copy over all constraints.
        ;; TODO convert VDC to fixed-delay? or can we just do it in the scheduler?
        ;; probably makes more sense in the scheduler as we execute
        ;; then do we need the VDC lemmas in the scheduler? I think so!
        (dolist (c (odo:state-plan-constraint-list orig-state-plan))
          (let ((extracted-c (odo:odo-copy c :var-map-fun #'var-map-fun)))
            (conditional-constraint-add-for-sol-plan out extracted-c)))
           ;; (when (odo:eval-expression (odo:constraint-expression extracted-c))
            ;;  (multiple-value-bind (new-c sup-c new-vars)
          ;;      (odo:transform-csp/constraint
            ;;(odo:add-constraint! out (odo:odo-copy c :var-map-fun #'var-map-fun))))
        ;; Copy over all episodes, if they are active.
        (dolist (ep (odo:state-plan-value-episode-list orig-state-plan))
          (let ((guard (odo:odo-copy (odo:annotation ep :kirk/guard) :var-map-fun #'var-map-fun)))
            (when (or (null guard) (odo:eval-expression guard :state-space sol))
              (odo:add-value-episode! out (make-episode-copy ep #'var-map-fun)))))
              ;;(odo:add-value-episode! out (odo:odo-copy ep :var-map-fun #'var-map-fun)))))
        (dolist (ep (odo:state-plan-goal-episode-list orig-state-plan))
          (let ((guard (odo:odo-copy (odo:annotation ep :kirk/guard) :var-map-fun #'var-map-fun)))
            (when (or (null guard) (odo:eval-expression guard :state-space sol))
              ;;(break "check guard for canonical")
              ;;(let ((copy-ep (odo:odo-copy ep :var-map-fun #'var-map-fun)))
                ;;(when (odo:annotation copy-ep :rmpl/control-program-placeholder)
              ;;(break "found placeholder during csp to state plan"))
              (push (odo:name (odo:start-event ep)) active-events)
              (push (odo:name (odo:end-event ep)) active-events)
              (odo:add-goal-episode! out (make-episode-copy ep #'var-map-fun)))))

        ;; Copy over any new temporal constraints corresponding to threats and
        ;; support.
        (dolist (c (odo:constraint-list sol))
          ;;(break "check causal link")
          (let ((causal-link-p (odo:annotation c :causal-link))
                (threat-p (odo:annotation c :threat)
                          ))
            (when (or causal-link-p threat-p)
              (let* ((expr (odo:constraint-expression c))
                     (operator (odo:application-operator expr))
                     ;; Semi-hacky... Assumes that all threats and causal links are
                     ;; guarded, which they currently are.
                     (guard (when (eql operator 'odo:->) (first (odo:application-arguments expr))))
                     (stc-expression (if (eql operator 'odo:->)
                                         (second (odo:application-arguments expr))
                                         expr)))
                (when causal-link-p
                  ;;(break "hit causal link")
                  (setf causal-link-p (odo:annotation c :planner/monitored-constraint)))

                (if (eql operator 'odo:->)
                  ;;(when causal-link-p
                  ;;(break "check if satisfied ~S" (odo:eval-expression guard :state-space sol)))
                   ;;(break "check if guard is canonical"))
                   (when (or (null guard) (odo:eval-expression guard :state-space sol))
                     ;; HACK: Why does ODO-COPY not work???
                     ;;(break "adding causal link")

                     (let ((from (var-map-fun (odo:application-argument-value stc-expression 'odo:from)))
                           (to (var-map-fun (odo:application-argument-value stc-expression 'odo:to)))
                           (lb (odo:application-argument-value stc-expression 'odo:lower-bound))
                           (ub (odo:application-argument-value stc-expression 'odo:upper-bound)))
                       (when (and
                              (member (odo:name from) active-events)
                              (member (odo:name to) active-events))
                         (odo:add-constraint! out (odo:make-constraint
                                                   (odo:simple-temporal
                                                    from to :lower-bound lb :upper-bound ub)
                                                   :annotations (list :causal-link causal-link-p
                                                                      :threat threat-p)))))
                       ;;(break "HERE ~A ~A ~A ~A" from to lb ub)
                       )
                   (let ((from (var-map-fun (odo:application-argument-value stc-expression 'odo:from)))
                           (to (var-map-fun (odo:application-argument-value stc-expression 'odo:to)))
                           (lb (odo:application-argument-value stc-expression 'odo:lower-bound))
                           (ub (odo:application-argument-value stc-expression 'odo:upper-bound)))
                   (when (and
                              (member (odo:name from) active-events)
                              (member (odo:name to) active-events))
                         (odo:add-constraint! out (odo:make-constraint
                                                   (odo:simple-temporal
                                                    from to :lower-bound lb :upper-bound ub)
                                                   :annotations (list :causal-link causal-link-p
                                                                      :threat threat-p))))))))))
        out))))

(defun event-in-chosen-plan (state-plan ev)
  (dolist (ep (odo:state-plan-goal-episode-list state-plan))
    (when (and
         (= (odo:event-name ev) (odo:event-name (odo:start-event ep)))
         (= (odo:event-name ev) (odo:event-name (odo:end-event ep))))
      (return-from event-in-chosen-plan t)))
  nil)

(defun conditional-constraint-add-for-sol-plan (state-plan c)
  (let* ((expr (odo:constraint-expression c))
         (operator (odo:application-operator expr)))
    ;;(when (eql operator 'odo:->)
      ;;(break "checking implies"))
    (if (eql operator 'odo:->)
        (when (odo:eval-expression (odo:application-argument-value expr 'odo:left))
          (odo:add-constraint! state-plan (odo:make-constraint (odo:application-argument-value expr 'odo:right))))
        (odo:add-constraint! state-plan c))))


(defun transform-constraint-for-sol-plan (state-plan c)
  (let* ((transforms (list (make-instance 'odo:enums-to-ints)
                           (make-instance 'odo:booleanize-conjunctions)
                           (make-instance 'odo:booleanize-disjunctions)
                           (make-instance 'odo:booleanize-reifs)
                           (make-instance 'odo:expression-to-references))))
    (multiple-value-bind (new-c sup-c new-vars)
        (odo:transform-csp/constraint transforms c)
      (odo:add-constraint! state-plan new-c)
      (dolist (sup sup-c)
        (odo:add-constraint! state-plan sup))
      (dolist (v new-vars)
        (odo:state-space-add! state-plan v)))))



(defun extract-temporal (c)
  (let ((expr (odo:constraint-expression c)))
    (if (eql (odo:operator expr) 'odo:->)
        (odo:argument-value expr 'odo:right)
        expr)))


(defun adjust-temporal-expr (expr now-ev now-time exec-time)
  (assert (eql (odo:operator expr) 'odo:simple-temporal))
  (let* ((old-lb (odo:argument-value expr 'odo:lower-bound))
         (old-ub (odo:argument-value expr 'odo:upper-bound))
         (new-lb (- old-lb (- now-time exec-time)))
         (new-ub (- old-ub (- now-time exec-time))))
    (odo:simple-temporal now-ev (odo:argument-value expr 'odo:to)
                         :lower-bound new-lb
                         :upper-bound new-ub)))

(defun make-adjusted-constraint (c now-ev now-time exec-time)
  (let* ((expr (odo:constraint-expression c)))
    (if (eql (odo:operator expr) 'odo:->)
        (odo:make-constraint (odo:-> (odo:argument-value expr 'odo:left)
                                 (adjust-temporal-expr (odo:argument-value expr 'odo:right)
                                  now-ev now-time exec-time)))
        (odo:make-constraint (adjust-temporal-expr expr now-ev now-time exec-time)))))


(defun executed-temporal-constraint-updates (planner now-ev)
  (let ((state-plan (planner-goal-state-plan planner)))
    (dolist (c (odo:state-plan-constraint-list state-plan))
      (let ((expr (extract-temporal c)))
        (when expr
          (let ((from-ev (odo:argument-value expr 'odo:from))
                (to-ev (odo:argument-value expr 'odo:to)))
            (when
                (odo:annotation from-ev :planner/executed)
              (when (string= (odo:name from-ev) "EV:30")
                (break "removing constraint from problem EV"))
              (odo:remove-constraint! state-plan c)
              (unless (odo:annotation to-ev :planner/executed)
                (odo:add-constraint! state-plan
                (make-adjusted-constraint c now-ev (get-current-horizon planner)
                                         (odo:annotation from-ev :planner/execution-time)))))))))))

(defun prune-unchosen-paths (planner solved)
  (let ((state-plan (planner-goal-state-plan planner))
        (locked-decisions '()))

        ;;For each executed episode (only need to check start event), list all decision variables that were chosen
        ;;to execute that episode
    ;;Then, go through every episode and constraint, removing whatever conflicts with the locked in decisions

    (dolist (ep (odo:goal-episode-list solved))
      (let ((corresponding-start (odo:state-space-get (odo:state-space state-plan)
                                                      (odo:name (odo:start-event ep))))
            (guard (odo:copy (odo:annotation ep :kirk/guard)
                            :var-map-fun (lambda (old-var)
                                           (odo:state-space-get state-plan (odo:variable-name old-var))))))
        ;;(break "check guard")
        (when (and guard
                   (odo:annotation
                    corresponding-start :planner/executed))

          (setf locked-decisions (append (odo:arguments guard) locked-decisions)))))
    ;;(break "check locked decisions")
    (dolist (c (odo:constraint-list state-plan))
      (let ((expr (odo:constraint-expression c)))
        (when (eql (odo:operator expr) 'odo:->)
          (when (is-disjoint-guard (odo:argument-value expr 'odo:left) (apply #'odo:odo-and locked-decisions))
            (odo:remove-constraint! state-plan c)))))
    (dolist (ep (odo:goal-episode-list state-plan))
      (let ((guard (odo:copy (odo:annotation ep :kirk/guard)
                             :var-map-fun (lambda (old-var)
                                            (odo:state-space-get state-plan (odo:variable-name old-var))))))
        (when (is-disjoint-guard guard (apply #'odo:odo-and locked-decisions))
          (odo:remove-goal-episode state-plan (odo:name ep)))))
    (dolist (ep (odo:value-episode-list state-plan))
      (let ((guard (odo:copy (odo:annotation ep :kirk/guard)
                             :var-map-fun (lambda (old-var)
                                            (odo:state-space-get state-plan (odo:variable-name old-var))))))
        (when (is-disjoint-guard guard (apply #'odo:odo-and locked-decisions))
          (odo:remove-value-episode state-plan (odo:name ep)))))))

(defun reduce-state-plan (planner now-ev)
  ;;any event without any attached constraints needs to be removed
  ;;Any constraints that self loop need to be removed)
  (let ((state-plan (planner-goal-state-plan planner))
        (valid-events (make-hash-table :test #'eql))
        (non-events '())
        )
    (dolist (c (odo:constraint-list state-plan))
      (let* ((expr (extract-temporal c))
             (from (odo:argument-value expr 'odo:from))
             (to (odo:argument-value expr 'odo:to)))
        (setf (gethash (odo:name from) valid-events) from)
        (setf (gethash (odo:name to) valid-events) to)))
    (setf (gethash (odo:name (odo:start-event state-plan)) valid-events) (odo:start-event state-plan))
    (odo:add-constraint! state-plan
                         (odo:make-constraint (odo:simple-temporal (odo:start-event state-plan)
                                                                    now-ev
                                                                   :lower-bound (get-current-horizon planner)
                                                                   :upper-bound (get-current-horizon planner))))
    (dolist (var (odo:state-space-list (odo:state-space state-plan)))
      (when (not (odo:event-p var))
        ;;(format t "adding ~S to non-events~%" (odo:name var))
        (push var non-events)))


    (dolist (ep (odo:goal-episode-list state-plan))
      (when (odo:annotation (odo:start-event ep) :planner/executed)
        (setf (odo:temporal-constraint ep)
              (make-adjusted-constraint (odo:temporal-constraint ep) now-ev
                                        (get-current-horizon planner)
                                        (odo:annotation (odo:start-event ep) :planner/execution-time)))
        (setf (odo:start-constraints ep) nil)
        (setf (odo:start-event ep) now-ev))

      (when (odo:annotation (odo:end-event ep) :planner/executed)
        (odo:remove-goal-episode state-plan (odo:name ep))))
    (dolist (ep (odo:value-episode-list state-plan))
      (when (odo:annotation (odo:start-event ep) :planner/executed)

        (setf (odo:temporal-constraint ep)

              (make-adjusted-constraint (odo:temporal-constraint ep) now-ev
                                        (get-current-horizon planner)
                                        (odo:annotation (odo:start-event ep) :planner/execution-time)))
        (setf (odo:start-event ep) now-ev))
      (when (odo:annotation (odo:end-event ep) :planner/executed)
        (odo:remove-value-episode state-plan (odo:name ep))))


    (labels ((reduce-events (ev)
               (gethash (odo:name ev) valid-events (if (odo:event-p ev) now-ev nil))))
      (let ((out (odo:copy state-plan :var-map-fun #'reduce-events)))
        (dolist (var non-events)
          ;;(break "adding ~S" (odo:name var))
          (unless (odo:state-space-get (odo:state-space out) (odo:name var) nil nil)
            ;;(break "adding ~S" (odo:name var))
            (odo:state-space-add! out var)))

        ;;(break "check out")
        out))))



(defun get-produces-from-world-state (world-state)
  (let ((reqs nil))
    (labels ((build-req (key val)
               (push (make-req :variable-name key :value (car val) :guard nil) reqs)))
      (maphash #'build-req world-state)
      ;;(break "check reqs")
      reqs)))

(defun condense-state-plan (planner solved)
  (let ((state-plan (planner-goal-state-plan planner))
        (now-ev (odo:make-event :name (format nil "NOW:~S" (get-current-horizon planner))
                                :annotations (list
                                              :rmpl/earliest-time (get-current-horizon planner)
                                              :kirk/produces
                                              (get-produces-from-world-state (get-current-world-state planner))))))
    (executed-temporal-constraint-updates planner now-ev)
    (prune-unchosen-paths planner solved)
    ;;(break "reducing state plan")

    (setf (planner-goal-state-plan planner) (reduce-state-plan planner now-ev))

    ;;(break "check reduced plan!")
    ))

(defun has-placeholders (planner)
  (let ((state-plan (planner-goal-state-plan planner)))
    (dolist (ep (odo:goal-episode-list state-plan))
      (when (odo:annotation ep :rmpl/control-program-placeholder)
        (return-from has-placeholders t)))))

(defun next-plans (planner)
  ;;(break "getting next plan")

  (let* ((csp (state-plan-to-csp planner (planner-goal-state-plan planner)))
         (solver (opsat-v3:make-csp-solver csp
                                  :search-method :depth-first ;;:branch-and-bound
                                  :search-method-initargs '(:split-on-constraints-p nil)
                                  :constraint-system-description opsat-v3/all:*temporal-network-solving-constraint-system-description*
                                  :temporal-network-solver ;:stn-consistency
                                                 :stnu-dynamic-controllability
                                  :model-modification-callback
                                  (lambda (csp cost)
                                    (format t "~S~%" cost)
                                    (model-modification-callback planner csp cost))))
         (csp-solution (opsat-v3:next-solution solver)))
    ;;(break "check csps")
    (setf (get-num-consistency-calls planner)
          (opsat-v3/search/depth-first::dfs/num-consistency-called (opsat-v3/csp-solver::csp-solver/search-tree solver)))
    (format t "num-consistency calls: ~S" (get-num-consistency-calls planner))
    (when (= (odo:planning-horizon (planner-goal-state-plan planner)) 299)
      (break "check wipeout"))
    (if csp-solution
        
        (let ((empty (format t "Solved CSP"))
              (solved (csp-solution-to-state-plan planner csp-solution))
              (preamble (planner-model-modification-preamble planner)))
          ;;(tn:dot-visualize
          ;; (rmpl/state-plan/state-plan::state-plan-to-stnu

          ;;  solved)
          ;; (format nil "../home/lisp/common-lisp/enterprise/kirk-v2/test/expanded-state-plan-vis-t-~d.pdf" (odo:planning-horizon (planner-goal-state-plan planner))))
           ;;(break "check solved")
          (when (and preamble csp-solution)
            (funcall preamble (odo:serialize-to-string solved)))
          ;;(if (has-placeholders planner)
          ;;    (progn

           ;;     (simulate-event-updates planner solved)
           ;;     (update-monitored-events planner);
           ;;     (expand-state-plan (planner-goal-state-plan planner) csp-solution planner)
           ;;     (condense-state-plan planner solved)
                ;;(tn:dot-visualize
           ;;(rmpl/state-plan/state-plan::state-plan-to-stnu

                 ;;(planner-goal-state-plan planner))
           ;;(format nil "../home/lisp/common-lisp/enterprise/kirk-v2/test/post-expand-t-~d.pdf" (odo:planning-horizon (planner-goal-state-plan planner))))
          ;;     (next-plans planner))
          (print "finished planning")
          (list (csp-solution-to-state-plan planner csp-solution) (get-num-consistency-calls planner)))
        (progn
          ;;(tn:dot-visualize
           ;;(rmpl/state-plan/state-plan::state-plan-to-stnu

            ;;(planner-goal-state-plan planner))
           ;;(format nil "../home/lisp/common-lisp/enterprise/kirk-v2/test/failed-to-find-t-~d.pdf" (odo:planning-horizon (planner-goal-state-plan planner))))
          (break "failed to find ")
          (expand-state-plan (planner-goal-state-plan planner) csp-solution planner)
          (next-plans planner)))))

    ;;Start of plan requirements -- we have a newly expanded plan that needs to be solved
    ;;We build a CSP for that plan from scratch
    ;;We will immediately just attempt to solve the current version of the plan
    ;;One of two outcomes occur: either we get a solution as output, or we do not
    ;;If we get an output solution, we send it via the bridge, otherwise we don't
    ;;Either way, we attempt to expand the plan. If there are no placeholders to expand, we return our solution
    ;;If there were placeholders to expand, we expand them, and then check the current state of execution

    ;;In checking the current state of execution, we have a list of events that have been executed.
    ;;We mark of these events for removal, and also update the current world state based off of the most recent
    ;;kirk produces that have been executed
    ;;Before we officially remove all events, we create a condensed target that represents "now"
    ;;For every event that we remove, we want to check all of the temporal constraints that relate to that event
    ;;If a constraint is between two executed events, then we remove the constraint entirely
    ;;If a constraint is between an executed event, and a future event, we adjust the  bounds on that constraint based
    ;;On the delta between "now" and the time the event was executed
    ;;We then add a constraint between the start event and "now" that represents the time of "now"
    ;;"now" should be exactly the time of the most recent executed event
    ;;Episodes where both events have been executed need to be removed
    ;;Episodes where only one event has been executed remain with "now" as their new start event (all at-start requirements are also removed)

(defun simulate-event-updates (planner solved)
  ;;we say that the current "execution time" is one horizon behind the current execution horizon.
  ;;We "execute" every event in solved that has a time that is before "execution time"
  ;;This means we want to add them to the monitored events queue
  ;;Then we want to process the queue at the end
  (let ((observed-events '())
        ;;(execution-time (odo:planning-horizon (planner-goal-state-plan planner))))
        (execution-time (- (odo:planning-horizon (planner-goal-state-plan planner)) 30)))
    (format t "simulating at execution time ~d ~%" execution-time)

    (dolist (stc (odo:constraint-list solved))
      (let* ((expr (odo:constraint-expression stc))
             (start-ev (odo:argument-value expr 'odo:from))
             (end-ev (odo:argument-value expr 'odo:to)))
        (when (and
               (odo:annotation end-ev :rmpl/earliest-time)
               (not (odo:annotation start-ev :rmpl/earliest-time)))
          (break "end event executed without start ~% Start: ~S~% End ~S" (odo:name start-ev)
                 (odo:name end-ev)))
        (when (and (odo:annotation start-ev :rmpl/earliest-time)
            (< (odo:annotation start-ev :rmpl/earliest-time) execution-time))
          (push (odo:make-event
                 :name (odo:name start-ev)
                 :uncontrollable-p (odo:uncontrollable-p start-ev)
                 :min (odo:annotation start-ev :rmpl/earliest-time)
                 :max (odo:annotation start-ev :rmpl/earliest-time)
                 :annotations (odo:annotation-plist start-ev))
                observed-events))
        (when (and (odo:annotation end-ev :rmpl/earliest-time)
            (< (odo:annotation end-ev :rmpl/earliest-time) execution-time))
          (push (odo:make-event
                 :name (odo:name end-ev)
                 :uncontrollable-p (odo:uncontrollable-p end-ev)
                 :min (odo:annotation end-ev :rmpl/earliest-time)
                 :max (odo:annotation end-ev :rmpl/earliest-time)
                 :annotations (odo:annotation-plist end-ev))
                observed-events))))

    (dolist (ep (odo:goal-episode-list solved))
      (let* ((start-ev (odo:start-event ep))
             (end-ev (odo:end-event ep))
             (start-time (odo:annotation start-ev :rmpl/earliest-time))
             (end-time (odo:annotation end-ev :rmpl/earliest-time)))
        (when (and start-time
            (< start-time execution-time))
          ;;(break "adding simulated event")
          (push (odo:make-event
                 :name (odo:name start-ev)
                 :uncontrollable-p (odo:uncontrollable-p start-ev)
                 :min start-time
                 :max start-time
                 :annotations (odo:annotation-plist start-ev))
                observed-events))
        (when (and end-time
                   (< end-time execution-time))
          ;;(break "adding simulated event")
          (push (odo:make-event
                 :name (odo:name end-ev)
                 :uncontrollable-p (odo:uncontrollable-p end-ev)
                 :min end-time
                 :max end-time
                 :annotations (odo:annotation-plist end-ev))
                observed-events))))
      (setf (get-monitored-events planner) observed-events)))


(defun next-plans-old (planner)
  (print (planner-goal-state-plan planner))
  (print "got goal-state-plan")
  (let ((solver (planner-csp-solver planner)))
    (setf (get-mission-start planner) (mtk-executive::clock-timestamp (get-planner-clock planner)))
    (when (not (planner-done-p planner))
      (let ((csp-solution (opsat-v3:next-solution solver)))
        (if (null csp-solution)
            (progn
              (break "failed to find solution")
              (tn:dot-visualize

     (rmpl/state-plan/state-plan::state-plan-to-stnu
      (planner-goal-state-plan planner))
      ;;(rmpl/state-plan/state-plan::simplify-state-plan (odo:copy state-plan)))
                  (format nil "../home/lisp/common-lisp/enterprise/kirk-v2/test/failed-plan.pdf")
                  :format :pdf)
              )
          (list (csp-solution-to-state-plan planner csp-solution)))))))
