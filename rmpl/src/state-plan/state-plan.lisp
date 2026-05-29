
;;;; This file is a hierarchical temporal constraint automata evaluator. It is
;;;; responsible for walking a control program (expressed as an HTCA) and
;;;; creating a state plan expressing the run.

(uiop:define-package #:rmpl/state-plan/state-plan
    (:use #:cl
          #:cl-ppcre
          #:anaphora
          #:alexandria
          #:iterate
          #:rmpl/automata/odo-automata
          #:rmpl/control-programs
          #:rmpl/mop/control-program
          #:rmpl/utils/is-rmpl-event-p
          #:rmpl/utils/distance-graph
          ;;#:rmpl/utils/floyd-warshall
          ;;#:rmpl/utils/state-plan-to-stnu
          )
  (:local-nicknames (#:utils #:rmpl/utils/distance-graph)
                    (#:tn #:temporal-networks)
                    (#:op #:opsat-v3/subsolvers/temporal-networks/common))

  (:import-from #:odo)
  (:import-from #:rmpl/lang)
  (:export #:control-program-to-state-plan))

(in-package #:rmpl/state-plan/state-plan)

(defvar *event-map*)

(defvar *event-count* 0)

(defvar *constraint-count* 0)


;; TODO specialize ensure-event on types of locations
;; if primitive-function-location, grabe the automaton's primitive function name and make an event with it!
(defun ensure-event (start-or-end location state-plan &key (uncontrollable-p nil) (name nil) (guard nil))
  (check-type start-or-end (member :start :end))
  (when (= (hash-table-count (odo:get-event-map state-plan)) 1)
    (setf *event-count* 0))
  ;;(break "check event map")
  ;;(when (= (hash-table-count (odo:get-event-map state-plan)) 17)
   ;; (break "single element event map: ~S" *event-map*))
  (when (null location)
    (break "empty loc"))
  (multiple-value-bind (existing exists-p) (gethash (list start-or-end location) (odo:get-event-map state-plan))
    ;;(break "fetched event: ~S ~S and found ~S" start-or-end location existing)
    (if exists-p
        (progn
          (assert (or (not uncontrollable-p)
                      (equal uncontrollable-p (odo:uncontrollable-p existing))))
          (when (and (not (null name))
                     (string= (subseq (odo:name existing) 0 2) "EV"))
            ;;(break "updating ~S to ~S" (odo:name existing) name)
            (odo:name-update existing name))
          existing)
        (progn
          ;;(format t "adding new event for loc ~S at ~S with uncontrollable ~S ~%" location start-or-end uncontrollable-p)
          (setf (gethash (list start-or-end location) (odo:get-event-map state-plan))
                (if (not (null name))
                    (odo:make-event :uncontrollable-p uncontrollable-p
                                    :name name :annotations (list :rmpl/guard guard))
                    (progn
                      (incf *event-count*)

                      (odo:make-event :name (format nil "EV_~S" *event-count*)
                       :uncontrollable-p uncontrollable-p :annotations (list :rmpl/guard guard)))))))))


(defun state-plan-to-stnu (state-plan)
  "Extract a temporal-networks:stnu from an odo:state-plan. Assume the plan is already known to be
   controllable."
  ;; (handler-bind ((error #'invoke-debugger)) (error state-plan))
  (let* ((network (tn:make-simple-temporal-network-with-uncertainty (odo:name state-plan)))
         (stcs (odo:constraint-list state-plan))
         (episodes (odo:goal-episode-list state-plan))
         (uncontrollable-events (make-hash-table :test #'equal)))

    ;; convert and add STC constraints into a temporal network.
    (iter (for stc in stcs)
          (for contingent-p = (typep (odo:type stc)
                                     'odo:contingent-constraint))
          (let ((res (op:process-constraint stc network nil
                                         :contingent-p contingent-p
                                         :uncontrollable-events uncontrollable-events
                                         :risk-allocation nil)))
            (when (eql res :UNCONTROLLABLE)
              (error "scheduler received uncontrollable state plan"))))

    ;; pull STC constraints from episodes and add them into the same temporal network.
    (iter (for episode in episodes)
          (for temporal-constraint = (odo:temporal-constraint episode))
          ;; TODO I'm sure this can be simplified. look up how to use `for' with `typep'
          (when temporal-constraint
            ;; making a constraint doesn't seem necessary when compiling an STNU from RMPL
            (let* ((contingent-p (typep (odo:type temporal-constraint)
                                        'odo:contingent-constraint))
                   (res (op:process-constraint temporal-constraint network nil
                                            :contingent-p contingent-p
                                            :uncontrollable-events uncontrollable-events
                                            :risk-allocation nil)))
              (if (eql res :UNCONTROLLABLE)
                (error "scheduler received uncontrollable state plan")))))
    network))

(defun early-time-search (state-plan target-event debug)
  ;;We try just a simple depth-first search that terminates whenever we find an event with
  ;;the :rmpl/earliest-time annotation, and we take the max time over those
  (setf (odo:annotation (odo:start-event state-plan) :rmpl/earliest-time) 0)
  ;;(when (odo:annotation target-event :rmpl/is-placeholder-event)
   ;; (break "hit placeholder event"))
    ;;(return-from early-time-search most-positive-fixnum))
  (if (odo:annotation target-event :rmpl/earliest-time)
      ;;(when debug
      ;;  (break "hit earliest-time"))
      (odo:annotation target-event :rmpl/earliest-time)
      (let ((early-time (cond
                          ((odo:annotation target-event :rmpl/choice-end) most-positive-fixnum)
                          (t 0)))
            (paths-followed 0)
            (starts nil))

        (dolist (c (odo:constraint-list state-plan))
          (let ((expr (utils::extract-temporal-expr (odo:expression c))))
            (when (and expr
                       (eql target-event (odo:application-argument-value expr 'odo:to)))
                       ;;(not (odo:annotation (odo:application-argument-value expr 'odo:from) :rmpl/is-placeholder-event)))
              (push expr starts))))
        (dolist (expr starts)
          (setf paths-followed (+ paths-followed 1))
          (let* (
                 (next-event (odo:application-argument-value expr 'odo:from))
                 (new-time (early-time-search state-plan next-event debug))
                 (new-early-time (+ new-time (odo:argument-value expr 'odo:lower-bound))))
            ;;(when (> paths-followed 1)
            ;;  (break "check search"))
            (if (odo:annotation target-event :rmpl/choice-end)
                (progn
                  ;;(break "check correct early time")
                  ;;NOTE: this is min if we want to guarantee that everything that could occur within the horizon is considered, but it is MAX if we want to ensure we consider all parts of each branch before considering what comes after
                  (alexandria:minf early-time new-early-time))
                (alexandria:maxf early-time new-early-time))))
      ;;(when (> paths-followed 1)
      ;;  (break "followed multiple-paths"))

      ;;(when (= early-time 0)
        ;;(tn:dot-visualize (state-plan-to-stnu state-plan)
        ;;                  "../home/lisp/common-lisp/enterprise/kirk-v2/test/early-search.pdf"
        ;;                  :format :pdf)
        ;;(break "check state plan ~S from starts: ~% ~S" paths-followed starts))
        (when (< early-time most-positive-fixnum)
          (setf (odo:annotation target-event :rmpl/earliest-time) early-time))
        early-time)))


(defun earliest-timing (state-plan target-event debug)
  ;;(when debug
  ;;
  (let ((out (early-time-search state-plan target-event debug)))
    ;;(when (> out 13)
      ;;(tn:dot-visualize (state-plan-to-stnu state-plan)
      ;;                "../home/lisp/common-lisp/enterprise/kirk-v2/test/early-search.pdf"
      ;;               :format :pdf))
      ;;(format t "Event ~S early time -- ~D~%" (odo:name target-event) out))
      ;;(break "check stnu"))
    out))
  ;;(earliest-timing-old state-plan target-event))

(defun earliest-timing-old (state-plan target-event)
  ;;Take all shortest paths to the start event of the state plan
  ;;go through state plan constraints to the find the constraints that link the start event of target episode to any event in the state plan
  ;;Take the maximum time of all of the lower bounds of these events, and add whatever lower bound comes from their resultant constraint
  ;;This gives us the earliest point in time that this event can be scheduled
  ;;return this value (because if its less than our horizon we want to add it to our state plan for opsat

  (handler-case
  (let* ((d-graph (utils::make-distance-graph-from-state-plan state-plan :augmentedp nil))
        (start-event (odo:start-event state-plan))
         ;;(target-event (odo:start-event target-episode))
         (apsp-ver (utils::apsp-graph d-graph)))
    (when (= (utils::number-of-nodes apsp-ver) 1)
      (return-from earliest-timing-old 0))
    (when (and
           (= (abs (utils::distance apsp-ver (utils::event-index apsp-ver target-event)
                                    (utils::event-index apsp-ver start-event)))
              utils::+double-inf+)
           (> (utils::number-of-nodes apsp-ver) 1))



      (tn:dot-visualize (state-plan-to-stnu state-plan)
                                    "../home/lisp/common-lisp/enterprise/kirk-v2/test/infinite-asps.pdf"
                                    :format :pdf)
      (break "apsp check ")
      (return-from earliest-timing-old utils::+double-inf+)

      ;;(break "wrote to file")
      );;~S" (abs (utils::distance apsp-ver (utils::event-index apsp-ver target-event)
                       ;;                          (utils::event-index apsp-ver start-event))))
    (let ((out (abs (utils::distance apsp-ver (utils::event-index apsp-ver target-event)
                                     (utils::event-index apsp-ver start-event)))))
      ;;(when (> out 0)
      ;;  (break "check graph"))
      out))



  (rmpl/utils/floyd-warshall::negative-cycle (c)
                  (break "hit negative cycle, doing dot viz")
                  (tn:dot-visualize (state-plan-to-stnu state-plan)
                                    "../home/lisp/common-lisp/enterprise/kirk-v2/test/negative-cycle.pdf"
                                    :format :pdf)
    utils::+double-inf+))

  )

(defun insert-automaton-into-state-plan! (automaton state-plan guards)
  (let ((odo-type (odo:type automaton)))
    (%insert-automaton-into-state-plan! automaton odo-type state-plan guards)))

(defun make-guarded-constraint (expr guards &key contingent-p annotations)
  ;; TODO: Fix by not ignoring guards.
  (declare (ignore guards))
  ;;(when guards
  ;;    (break "guarding constraint"))
  (incf *constraint-count*)
  (odo:make-constraint
                        (if guards
                            (odo:-> (apply #'odo:odo-and guards) expr)
      expr)
                        :name (format nil "C_~S" *constraint-count*)
                       :contingent-p contingent-p
                       :annotations annotations))

(defmethod insert-placeholder-into-state-plan! (automaton state-plan)
  (break "adding placeholder")
  (let ((start-event (ensure-event :start automaton state-plan))
        (end-event (ensure-event :end automaton state-plan)))
    (odo:add-goal-episode! state-plan
                           (odo:make-episode
                          :start-event start-event
                          :end-event end-event
                          :activity-args
                          (odo:annotation automaton :rmpl/control-program-placeholder-args)

                          :annotations (list :rmpl/control-program-placeholder
                                             (odo:annotation automaton :rmpl/control-program-placeholder)
                                             :rmpl/control-program-placeholder-function-name
                                             (odo:annotation automaton :rmpl/control-program-placeholder-function-name)
                                             :rmpl/control-program-placeholder-guards
                                             nil)))))

(defun insert-loc-as-placeholder-into-state-plan! (automaton state-plan guards)
  ;;(break "adding temporal placeholder bad")

  ;;There are two types of automatons to turn into placeholders
  ;;There are primitives, and composites
  ;;primitives should be treated like depth-based placeholders
  ;;non-primitives should be treated differently, in that they should store their exact automaton location for
  ;;further expansion
;;  (unless (odo:annotation automaton
;;                          :rmpl/primitive-function-name)
  ;;(break "adding placeholder")
      (let ((start-event (ensure-event :start automaton state-plan))
            (end-event (ensure-event :end automaton state-plan)))
        (setf (odo:annotation end-event :rmpl/is-placeholder-event) t)
        (setf (odo:annotation end-event :rmpl/earliest-time) (odo:annotation start-event :rmpl/earliest-time))
        (odo:add-goal-episode! state-plan
                           (odo:make-episode
                          :start-event start-event
                          :end-event end-event
                          :temporal-constraint (make-guarded-constraint
                                                (odo:simple-temporal start-event end-event :lower-bound 0)
                                                guards)
                          :activity-args  (odo:annotation automaton :rmpl/primitive-function-args)
                          :annotations (list
                                        :kirk/guard (when guards (apply #'odo:odo-and guards))
                                        :rmpl/control-program-placeholder t
                                             :rmpl/control-program-placeholder-function-name
                                             (odo:annotation automaton
                                                             :rmpl/primitive-function-name)
                                             :rmpl/control-program-placeholder-automaton-location
                                             automaton
                                             :rmpl/control-program-placeholder-guards
                                             nil
                                             :rmpl/control-program-outgoing-transitions
                                             (odo:outgoing-transitions automaton))))))

        ;;(odo:add-constraint! state-plan (make-guarded-constraint
        ;;                                 (odo:simple-temporal start-event
        ;;                                                      end-event
        ;;                                                      :lower-bound (odo:planning-horizon state-plan)
        ;;                                                      )
        ;;                                 guards))))


(defgeneric %insert-automaton-into-state-plan! (automaton type state-plan guards))

(defmethod %insert-automaton-into-state-plan! :before (automaton type state-plan guards)
  (when (and ;;(not (typep type 'odo:odo-primitive-location))
             (odo:annotation automaton :rmpl/control-program-placeholder))
    (continue-control-program-expansion! automaton)))

(defmethod %insert-automaton-into-state-plan! (automaton
                                               (type odo:odo-hierarchical-automaton-all)
                                               state-plan
                                               guards)
  (let ((start-event (ensure-event :start automaton state-plan))
        (end-event (ensure-event :end automaton state-plan)))
    ;; TODO: Make adding this constraint configurable. It can likely help with
    ;; conflict detection by providing a "less guarded" negative cycle.
    ;;
    ;; (odo:add-constraint! state-plan (make-guarded-constraint
    ;;                                  (odo:simple-temporal start-event end-event
    ;;                                                       :lower-bound 0)
    ;;                                  guards))

    (iter
      (for child-location :in (location-locations automaton))
      (odo:add-constraint! state-plan (make-guarded-constraint
                                       (odo:simple-temporal start-event
                                                            (ensure-event :start child-location state-plan)
                                                            :lower-bound 0
                                                            :upper-bound 0)
                                       guards))
      (odo:add-constraint! state-plan (make-guarded-constraint
                                       (odo:simple-temporal (ensure-event :end child-location state-plan)
                                                            end-event
                                                            :lower-bound 0
                                                            :upper-bound 0
                                                            )
                                       guards))
      (insert-automaton-into-state-plan! child-location state-plan guards))))


(defmethod %insert-automaton-into-state-plan! (automaton
                                               (type odo:odo-hierarchical-automaton-xor)
                                               state-plan
                                               guards)

  (if (location-default-entry automaton)
      (insert-automaton-into-state-plan-seq automaton state-plan guards)
      (insert-automaton-into-state-plan-choice automaton state-plan guards)))


(defmethod insert-automaton-into-state-plan-choice (automaton

                                                     state-plan
                                                     guards)
  (let ((start-event (ensure-event :start automaton state-plan))
        (end-event (ensure-event :end automaton state-plan))
        (choice-var (odo:make-integer-variable :min 0
                                               :max (- (length (location-locations automaton)) 1))))
    ;;:annotations (list :priority 1))))
    (setf (odo:annotation end-event :rmpl/choice-end) t)
    (odo:state-space-add! (odo:state-space state-plan) choice-var)
    (loop for child-location in (location-locations automaton) and idx from 0 do
      (let* ((new-guard (odo:equal choice-var idx))
             (new-guard-list (list* new-guard guards)))

        (odo:add-constraint! state-plan (make-guarded-constraint
                                         (odo:simple-temporal start-event
                                                              (ensure-event :start child-location state-plan)
                                                              :lower-bound 0
                                                              :upper-bound 0)
                                         new-guard-list))
        (insert-automaton-into-state-plan! child-location state-plan new-guard-list)
        (odo:add-constraint! state-plan (make-guarded-constraint
                                         (odo:simple-temporal (ensure-event :end child-location state-plan)
                                                              end-event
                                                              :lower-bound 0
                                                              )
                                         new-guard-list))
        ))))


;;(defmethod insert-automaton-into-state-plan-loop (automaton
;;                                                  state-plan
;;                                                  loops
;;                                                  guards)
;;  (let ((start-event (ensure-event :start automaton loops state-plan))
;;        (end-event (ensure-event :end automaton loops state-plan)))




(defmethod insert-automaton-into-state-plan-seq (automaton

                                               state-plan
                                               guards)
  ;; FIXME: Only handles a simple sequence currently
  (let ((start-event (ensure-event :start automaton state-plan))
        (end-event (ensure-event :end automaton state-plan))
        ;; FIXME: Odo should export a similar function...
        (entry-location (location-default-entry automaton)))

    ;; TODO: Make adding this constraint configurable. It can likely help with
    ;; conflict detection by providing a "less guarded" negative cycle.
    ;;
    ;; (odo:add-constraint! state-plan (make-guarded-constraint
    ;;                                  (odo:simple-temporal start-event end-event
    ;;                                                       :lower-bound 0)
    ;;                                  guards))

    (odo:add-constraint! state-plan (make-guarded-constraint
                                     (odo:simple-temporal start-event (ensure-event :start entry-location state-plan)
                                                          :lower-bound 0
                                                          :upper-bound 0)
                                     guards))

    (let ((visited (make-hash-table :test 'eq))
          (ending-locs nil))
      (labels ((get-next-locs-and-guards (current-loc)
                 (let ((transitions (odo:outgoing-transitions current-loc)))
                   ;;(break "check transitions for guards")
                   (mapcar #'(lambda (transition)
                               (let ((branches (odo:branches transition)))
                                 (assert (length= 1 branches))
                                 (cons (odo:target (first branches))
                                       (odo:guard transition))))
                           transitions)))
               (chase (loc guards)
                 (when (and (gethash loc visited)
                            (not (member loc ending-locs)))
                   (error "Can't currently handle multiple paths to the same location"))
                 (unless (gethash loc visited)
                   (setf (gethash loc visited) t)
                   ;;NOTE: this is where we add placeholders that reach our depth limit
                   ;;(if (odo:annotation loc :rmpl/control-program-placeholder)
                     ;;  (insert-placeholder-into-state-plan! loc state-plan)
                       (insert-automaton-into-state-plan! loc state-plan guards))




                       ;;NOTE: this is where we change out episodes with placeholders if they are past the planning horizon


                   (let ((locs-and-guards (get-next-locs-and-guards loc))
                         (previous-event (ensure-event :end loc state-plan)))
                     (dolist (loc-and-guard locs-and-guards)
                       (destructuring-bind (next-loc . next-guard)
                           loc-and-guard
                         ;;NOTE: old version propagated new guards backwards through the sequence, but I think we don't need it anymore
                         ;;(let ((guards (if next-guard
                         ;;                  (list* (odo:expression next-guard) guards)
                         ;;                  guards)))
                           (odo:add-constraint! state-plan (make-guarded-constraint
                                                            (odo:simple-temporal previous-event
                                                                                 (ensure-event
                                                                                  :start next-loc state-plan)
                                                                                 :lower-bound 0
                                                                                 :upper-bound 0)

                                                            guards))
                           ;;(when next-guard
                         ;;  (break "check guard"))
                         ;;(unless (>
                         ;;         (earliest-timing state-plan (ensure-event :start next-loc state-plan) nil)
                         ;;         (odo:planning-horizon state-plan))
                         (chase next-loc guards)))
                     (unless locs-and-guards
                       (push loc ending-locs)))))



        ;;(format t "primitive function name: ~S~%" (odo:annotation entry-location :rmpl/primitive-function-name))
          (if ;;(and
              ;; (odo:annotation entry-location :rmpl/primitive-function-name)
               ;;(and
               (>
                (earliest-timing state-plan start-event nil)
                (odo:planning-horizon state-plan)
                )
              ;;(not (eql (odo:annotation entry-location :rmpl/primitive-function-name) 'rmpl/lang/symbol-defs:noop)))
               (progn
                 ;;(format t "adding placeholder for ~D over ~D~%" (earliest-timing state-plan start-event nil) (odo:planning-horizon state-plan))
                ;;(break "inserting temporal placeholder early ~S" (odo:annotation entry-location :rmpl/primitive-function-name))

                (insert-loc-as-placeholder-into-state-plan! automaton state-plan guards))
              (chase entry-location guards))
        ;;(break "ending-locs check")
        ;;(assert ending-locs)
        (assert (every (lambda (x) (eql x (first ending-locs))) (rest ending-locs)))
      ;;(format t "~S~%" ending-locs)
        (when ending-locs
          (odo:add-constraint! state-plan (make-guarded-constraint
                                           (odo:simple-temporal (ensure-event :end (first ending-locs) state-plan)
                                                                end-event
                                                                :lower-bound 0
                                                                :upper-bound 0)
                                     guards)))))))

(defun extract-lb-from-tc (tc)
  (let ((expr (odo:constraint-expression tc)))
    (if (eql (odo:operator expr) 'odo:->)
        (let ((temporal-part (odo:argument-value expr 'odo:right)))
          (odo:argument-value temporal-part 'odo:lower-bound))
        (odo:argument-value expr 'odo:lower-bound))))

(defmethod %insert-automaton-into-state-plan! (automaton
                                               (type odo:odo-primitive-automaton)
                                               state-plan
                                               guards)
  ;;(break "inserting primitive automaton")
  ;; Check if this is a primitive function call
  (let ((function-name (odo:annotation automaton :rmpl/primitive-function-name))
        (args (odo:annotation automaton :rmpl/primitive-function-args)))
    ;;(break "HERE2 ~S" function-name)

    ;; Ensure every variable argument is entered into the state plan as a
    ;; variable.
    (dolist (arg args)
      (when (odo:variable-p arg)
        (odo:state-space-add! state-plan arg)))
    (when function-name
      ;; FIXME: Need some better way to pass around methods and their conditions,
      ;; effects, etc.
      ;;(break "handling function primitive")
      (cond
        ((eql function-name 'rmpl/lang:noop)
         ;;(break "found noop")
         ;; TODO: Decide if NOOPs should show up as episodes or just a [0,inf]
         ;; temporal constraint.
         ;;
         ;; (odo:add-episode! state-plan
         ;;                    (odo:make-episode :start-event (ensure-event :start automaton)
         ;;                                      :end-event (ensure-event :end automaton)
         ;;                                      :temporal-constraint
         ;;                                      (odo:simple-temporal (ensure-event :start automaton)
         ;;                                                           (ensure-event :end automaton)
         ;;                                                           :lower-bound 0)
         ;;                                      :activity-name function-name
         ;;                                      :activity-args args))
         (odo:add-constraint! state-plan
                              (make-guarded-constraint (odo:simple-temporal
                                                        (ensure-event :start automaton state-plan)
                                                        (ensure-event :end automaton state-plan)
                                                        :lower-bound 0)
                                                       guards)))
        (t
         (let* ((method (odo:annotation automaton :rmpl/primitive-function-method))
                (duration-fun (control-program-method/duration method))
                (requires-fun (control-program-method/requires method))
                (effect-fun (control-program-method/effect method))
                (contingent-p (control-program-method/duration-contingent-p method))
                (arg-names (mapcar (lambda (s) (string-downcase (symbol-name s)))
                                   (rmpl/mop/control-program::lambda-list-parameter-names
                                    (c2mop:method-lambda-list method))))


                ;;(empty-break (break "check episode name"))
                (start-event (ensure-event :start automaton state-plan
                                           :name (format nil "~A_START_~A" function-name *event-count*)
                                           :guard guards))

                (end-event (ensure-event :end automaton state-plan
                                         :uncontrollable-p contingent-p
                                         :name (format nil "~A_END_~A" function-name *event-count*)
                                         :guard guards))
                (empty (incf *event-count*))
                (early-time (earliest-timing state-plan start-event t))
                (arg-values (mapcar (lambda (x)
                                      (if (odo:domain-p x)
                                          (odo:value-list x)
                                          (list x)))
                                    args)))

           ;;(break "check arguments")

           (if (> early-time (odo:planning-horizon state-plan))
               (progn
                 ;;(break "placeholder from primitive ~S from ~S" (earliest-timing state-plan start-event nil) start-event)
                 (insert-loc-as-placeholder-into-state-plan! automaton state-plan guards))


               (progn
                 (flet ((handle-grounded-args (&rest grounded-args)
                          (let* ((base-tc (if duration-fun
                                        (apply duration-fun
                                               start-event
                                               end-event
                                               contingent-p
                                               grounded-args)
                                        (odo:make-constraint
                                         (odo:simple-temporal start-event end-event)
                                         ;;guards
                                         :contingent-p contingent-p)))
                                 (tc (if guards
                                         (make-guarded-constraint
                                          (odo:constraint-expression base-tc)
                                          guards
                                          :contingent-p contingent-p)
                                         base-tc))
                                 (unique-sym (gensym))
                                 (episode-name (format nil "~A_~S" function-name unique-sym))
                                 (guards (append (remove nil
                                                        (mapcar (lambda (var val)
                                                                  (when (odo:variable-p var)
                                                                    (odo:state-space-add! state-plan var)
                                                                    ;;(break "check state space")
                                                                    (odo:equal var val)))
                                                                args grounded-args))
                                                guards))
                                 (tc-lb (extract-lb-from-tc tc)))

                            ;;(when guards
                            ;;  (break "check guards"))
                            (setf (odo:annotation start-event :rmpl/earliest-time) early-time)
                            (setf (odo:annotation end-event :rmpl/earliest-time) (+ early-time tc-lb))
                            (multiple-value-bind (at-start over-all at-end)
                                (apply (uiop:ensure-function requires-fun) grounded-args)
                              (odo:add-goal-episode! state-plan
                                                     (odo:make-episode
                                                      :name episode-name
                                                      :start-event start-event
                                                      :end-event end-event
                                                      :conditional-p (not (null guards))
                                                      :activity-name function-name
                                                      :activity-args (grounded-to-state-spaces grounded-args state-plan)
                                                      :activity-arg-names arg-names
                                                      :temporal-constraint tc
                                                      :start-constraints at-start
                                                      :over-all-constraints over-all
                                                      :end-constraints at-end
                                                      :annotations (when guards
                                                                     (list :kirk/guard (apply #'odo:odo-and guards))))))
                            (multiple-value-bind (at-start at-end)
                                (apply (uiop:ensure-function effect-fun) grounded-args)
                              (odo:add-value-episode! state-plan
                                                      (odo:make-episode
                                                       :name episode-name
                                                       :start-event start-event
                                                       :end-event end-event
                                                       :conditional-p (not (null guards))
                                                       :activity-name episode-name
                                                       :activity-args (grounded-to-state-spaces grounded-args state-plan)
                                                       :activity-arg-names arg-names
                                                       :temporal-constraint tc
                                                       :start-constraints at-start
                                                       :end-constraints at-end
                                                       :annotations (when guards
                                                                      (list :kirk/guard (apply #'odo:odo-and guards)))))))))
                   (if (null arg-values)
                       (handle-grounded-args)
                       (apply #'map-product #'handle-grounded-args arg-values)))))))))))

;; NOTE this whole functionality needs to be redone when I better figure out
;; when it makes the most sense to add ALL variables to the state plan
;; doing it ad hoc feels bad
(defun grounded-to-state-spaces (args state-plan)
  (mapcar (lambda (x)
            (state-space-class-conversion state-plan x)) args))

;; NOTE DOCS: this function converts a grounded RMPL argument (specifically a class) to an odo state space
(defun state-space-class-conversion (state-plan arg)
  (let* ((state-variable-list (mapcar (lambda (x)
                                       (c2mop:slot-value-using-class
                                        (class-of arg) arg x))
                                      (c2mop:class-slots (class-of arg))))
         (new-state-space (odo:make-state-space)))
    ;;(break "adding vars to state space")
    (if state-variable-list
        (progn
          (dolist (var state-variable-list)
            (unless (odo:state-space-get state-plan (odo:name var) nil)
              (odo:state-space-add! state-plan var)))
          state-variable-list)
        arg)))
    ;;(dolist (var state-variable-list)
    ;;  (odo:state-space-add! new-state-space var))
   ;; new-state-space))


;; ;; FIXME: Need to specially handle primitive locations outside of this function
;; ;; (or change the name of this function)
(defmethod %insert-automaton-into-state-plan! (location
                                               (type odo:odo-primitive-location)
                                               state-plan
                                               guards)
  ;;(assert (null guards))
  (odo:add-constraint! state-plan (make-guarded-constraint
                                   (odo:simple-temporal (ensure-event :start location state-plan)
                                                        (ensure-event :end location state-plan)
                                                        :lower-bound 0
                                                        :upper-bound 0)
                                   guards))
  (awhen (odo:state-constraint-list location)
    ;;(break)
    (dolist (c it)
      (let ((expr (odo:expression c)))
        (assert (eql (odo:operator expr) 'odo:simple-temporal))
        (odo:add-constraint! state-plan
                             (odo:make-constraint
                              (odo:simple-temporal (apply #'ensure-event
                                                          (append (odo:annotation (odo:argument-value expr
                                                                                              'odo:from)
                                                                                  :rmpl/event-needs-resolving)
                                                                  (list state-plan)))
                                                   (apply #'ensure-event
                                                          (append (odo:annotation (odo:argument-value expr
                                                                                              'odo:to)
                                                                                  :rmpl/event-needs-resolving)
                                                                  (list state-plan)))
                                                   :lower-bound (odo:argument-value expr 'odo:lower-bound)
                                                   :upper-bound (odo:argument-value expr 'odo:upper-bound))))))))

(defun expand-state-plan-from-automata (automaton state-plan guards start-event end-event)
  (let ((*event-map* (make-hash-table :test 'equal)))

    (setf (gethash (list :start automaton) *event-map*) start-event)
    ;;(setf (gethash (list :end automaton) *event-map*) end-event)
    ;;(break "expanding from automaton")
    (insert-automaton-into-state-plan! automaton state-plan guards)
    (gethash (list :start automaton) *event-map*)))



(defun automaton-to-state-plan (automaton &key horizon)
  (let ((*event-map* (make-hash-table :test 'equal))
        (start-event (odo:make-event :value 0 :name "START")))
    (setf *constraint-count* 0)
    (setf (gethash (list :start automaton) *event-map*) start-event)

    (aprog1 (odo:make-state-plan :start-event start-event :planning-horizon horizon)
      (odo:create-event-map it)
      (setf (gethash (list :start automaton) (odo:get-event-map it)) start-event)
      (insert-automaton-into-state-plan! automaton it nil))))

(defun control-program-to-state-plan (control-program-designator args)
  "Given a control program and a list of arguments to apply it to, return a
state plan representing the evolution of the automaton. Currently cannot handle
recursive control programs."
  ;;(break "check stacks")

  (let ((automaton (control-program-automaton control-program-designator args)))
    ;;(time (values (simplify-state-plan (automaton-to-state-plan automaton)) automaton))))
    (time (values (automaton-to-state-plan automaton) automaton))))

(defun simplify-state-plan (state-plan)
  (let (equivalent-pairs
        (canonical-events (make-hash-table :test 'eq))
        (eliminated-events (make-hash-table :test 'eq))
        (event-history (make-hash-table :test 'equal))
        out)
    ;;(break "check state plan")
    ;; TODO make nested defuns (labels)
    (defun set-event-name-alias (eliminated canon)
      "Real event names from RMPL will match `+CONTROL-PROGRAM-NAME::[START|END]+'. Keep real names above
       all. We create a hash-table of name aliases that point back to either the original name, or
       the name of any RMPL control programs. The goal is to be able to look up the event names in
       the simplified state-plan to find the RMPL control-program names"
      (let ((canon-name (string (odo:name canon)))
            (elim-name (string (odo:name eliminated))))
        (multiple-value-bind (current-canon-name in-history-p) (gethash canon-name event-history)
          (let* ((re "^\\+[(A-Z)|\-]+::((START)|(END))\\+$")
                 (eliminated-is-rmpl-p (is-rmpl-event-p eliminated))
                 (canon-is-rmpl-p (is-rmpl-event-p canon))
                 (already-have-rmpl-p (and in-history-p
                                           (is-rmpl-event-p current-canon-name))))
            (when (odo:annotation eliminated :rmpl/earliest-time)
              (if (odo:annotation canon :rmpl/earliest-time)
                  (setf (odo:annotation canon :rmpl/earliest-time)
                        (min (odo:annotation canon :rmpl/earliest-time)
                             (odo:annotation eliminated :rmpl/earliest-time)))
                  (setf (odo:annotation canon :rmpl/earliest-time)
                        (odo:annotation eliminated :rmpl/earliest-time))))
            (cond (eliminated-is-rmpl-p
                   ;; save the RMPL control-program name

                   (setf (gethash canon-name event-history) elim-name))
                  (already-have-rmpl-p
                   ;; don't lose the RMPL control-program name
                   (setf (gethash canon-name event-history) current-canon-name))
                  (canon-is-rmpl-p
                   ;; use the name of the event if it is already the RMPL control-program name
                   (setf (gethash canon-name event-history) canon-name))
                  (t
                   ;; keep the old name so we can back it out
                   (setf (gethash canon-name event-history) elim-name)))))))

    (defun get-original-name (canon)
      "Given a canonical name, find the original name"
      (multiple-value-bind (name-in-history in-history-p)
          (gethash (string canon) event-history)
        (if (and in-history-p (not (equal name-in-history (string canon))))
            ;; recurse and see if this name we found has another alias
            (get-original-name name-in-history)
            ;; name is not in history, it must be original
            (string canon))))

    (defun is-placeholder-event (target-event state-plan)
      (dolist (ep (odo:goal-episode-list state-plan))
        (when (odo:annotation ep :rmpl/control-program-placeholder)
          (when (or
                 (string= (odo:name target-event) (odo:name (odo:start-event ep)))
                 (string= (odo:name target-event) (odo:name (odo:end-event ep))))
            (format t "found ~S is placeholder event for ~S~%" target-event ep)
            (return-from is-placeholder-event t))))
      nil)

    (defun belong-to-same-episode (start-event end-event state-plan)
      (dolist (ep (odo:goal-episode-list state-plan))
        (when (or
               (and
                (string= (odo:name start-event) (odo:name (odo:start-event ep)))
                (string= (odo:name end-event) (odo:name (odo:end-event ep))))
               (and
                (string= (odo:name end-event) (odo:name (odo:start-event ep)))
                (string= (odo:name start-event) (odo:name (odo:end-event ep)))))

          (return-from belong-to-same-episode t)))
      nil)


    (dolist (c (odo:state-plan-constraint-list state-plan))
      (let ((expr (odo:expression c)))
        (when (eql (odo:operator expr) 'odo:simple-temporal)
          (let ((from (odo:argument-value expr 'odo:from))
                (to (odo:argument-value expr 'odo:to))
                (lb (odo:argument-value expr 'odo:lower-bound))
                (ub (odo:argument-value expr 'odo:upper-bound)))
            (when (and (numberp lb)
                       (zerop lb)
                       (numberp ub)
                       (zerop ub)
                       (not (is-rmpl-event-p from))
                       (not (is-rmpl-event-p to)))

                       ;;(not (is-placeholder-event from state-plan)))
                       ;;(not (is-placeholder-event to state-plan)))
              ;; Put uncontrollable events in the "right" spot. The next chunk
              ;; of the code keeps the right events.
              ;;(when (is-placeholder-event from state-plan)
              ;;  (push from (gethash from canonical-events)))
              ;;(when (is-placeholder-event to state-plan)
              ;;  (push to (gethash to canonical-events)))
              (cond
                ((and (odo:uncontrollable-p from) (odo:uncontrollable-p to))
                 (error "cannot handle a [0, 0] between two uncontrollable events."))
                ((odo:uncontrollable-p from)
                 (push (cons to from) equivalent-pairs))
                (t
                 (push (cons from to) equivalent-pairs))))))))
    ;;(break "check eliminated events")
    ;;(tn:dot-visualize (state-plan-to-stnu state-plan)
     ;;                               "../home/lisp/common-lisp/enterprise/kirk-v2/test/pre-collapse.pdf"
     ;;                               :format :pdf)
    ;; Now go through and collapse
    ;;(break "check canon events")
    (dolist (pair equivalent-pairs)
      (multiple-value-bind (left-value left-exists-p) (gethash (car pair) canonical-events)
        (declare (ignore left-value))
        (multiple-value-bind (right-value right-exists-p) (gethash (cdr pair) canonical-events)
          (declare (ignore right-value))
          (multiple-value-bind (left-canonical left-eliminated-p) (gethash (car pair) eliminated-events)
            (multiple-value-bind (right-canonical right-eliminated-p) (gethash (cdr pair) eliminated-events)
              (cond
                ((and left-exists-p right-exists-p)
                 (appendf (gethash (car pair) canonical-events) (gethash (cdr pair) canonical-events))
                 (remhash (cdr pair) canonical-events)
                 (setf (gethash (cdr pair) eliminated-events) (car pair))
                 (set-event-name-alias (cdr pair) (car pair)))
                (left-eliminated-p
                 (push (cdr pair) (gethash left-canonical canonical-events))
                 (setf (gethash (cdr pair) eliminated-events) left-canonical)
                 ;;NOTE we need to prune the event mapping of eliminated events so we do not resurrect them
                 ;;(remhash (odo:name left-canonical) (odo:get-event-map state-plan))
                 (set-event-name-alias (cdr pair) left-canonical))
                (right-eliminated-p
                 (push (car pair) (gethash right-canonical canonical-events))
                 (setf (gethash (car pair) eliminated-events) right-canonical)
                 ;;NOTE we need to prune the event mapping of eliminated events so we do not resurret them
                 ;;(remhash (odo:name right-canonical) (odo:get-event-map state-plan))
                 (set-event-name-alias (car pair) right-canonical))
                (left-exists-p
                 (push (cdr pair) (gethash (car pair) canonical-events))
                 (setf (gethash (cdr pair) eliminated-events) (car pair))
                 (set-event-name-alias (cdr pair) (car pair)))
                (t
                 (push (car pair) (gethash (cdr pair) canonical-events))
                 (setf (gethash (car pair) eliminated-events) (cdr pair))
                 (set-event-name-alias (car pair) (cdr pair)))))))))
    ;;(break "check event lists")
    (handler-bind ((style-warning #'muffle-warning))
      (let ((copied-events (make-hash-table :test 'eq)))
        (labels ((reduce-events (ev)
                   (multiple-value-bind (copied-event copied-event-p) (gethash ev copied-events)
                     (cond
                       (copied-event-p
                        ;; overwrite event names so that we don't lose control-program function
                        ;; names from the input RMPL. without this step, we would likely lose any
                        ;; event names from the original control-program, which means we would see
                        ;; random event names like "EV1234" get dispatched instead of something
                        ;; useful like "+MY-TASK::START+"
                        (odo:name-update copied-event (get-original-name (odo:name copied-event)))
                        copied-event)
                       ((gethash ev canonical-events)

                        (setf (gethash ev copied-events) (odo:copy ev)))
                       ((gethash ev eliminated-events)
                        ;;(if (belong-to-same-episode ev (gethash ev eliminated-events) state-plan)
                        ;;    (setf (gethash ev copied-events) (odo:copy ev))
                            (reduce-events (gethash ev eliminated-events)))))))

          (setf out (odo:copy state-plan :var-map-fun #'reduce-events)))))
    ;;(tn:dot-visualize (state-plan-to-stnu out)
     ;;                               "../home/lisp/common-lisp/enterprise/kirk-v2/test/post-collapse.pdf"
     ;;                               :format :pdf)
    ;;(break "check canon events")

    ;;(break "check out")
    ;;(odo:serialize-to-file state-plan "../home/lisp/common-lisp/enterprise/kirk-v2/test/unsimplified-state-plan.json"
    ;;                       :if-exists :supersede)
    ;;(dolist (ev eliminated-events)
    ;;  (remhash (odo:name ev) (odo:get-event-map out)))
    (values canonical-events eliminated-events)
    (dolist (c (odo:constraint-list out))
      (let ((expr (odo:expression c)))
        (when (eql (odo:operator expr) 'odo:simple-temporal)
          (let ((from (odo:argument-value expr 'odo:from))
                (to (odo:argument-value expr 'odo:to)))
            (when (eql from to)
              (odo:remove-constraint! out c))))))
    ;;(odo:serialize-to-file out "../home/lisp/common-lisp/enterprise/kirk-v2/test/simplified-state-plan.json"
    ;;                         :if-exists :supersede)
    out))
