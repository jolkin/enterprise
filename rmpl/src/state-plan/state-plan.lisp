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
          #:rmpl/mop/control-program)
  (:import-from #:odo)
  (:import-from #:rmpl/lang)
  (:export #:control-program-to-state-plan))

(in-package #:rmpl/state-plan/state-plan)

(defvar *event-map*)


;; TODO specialize ensure-event on types of locations
;; if primitive-function-location, grabe the automaton's primitive function name and make an event with it!
(defun ensure-event (start-or-end location &key (uncontrollable-p nil) (name nil))
  (check-type start-or-end (member :start :end))
  (multiple-value-bind (existing exists-p) (gethash (list start-or-end location) *event-map*)
    (if exists-p
        (progn
          (assert (or (not uncontrollable-p)
                      (equal uncontrollable-p (odo:uncontrollable-p existing))))
          (when (not (null name))
            (odo:name-update existing name))
          existing)
        (setf (gethash (list start-or-end location) *event-map*)
              (if (not (null name))
                  (odo:make-event :uncontrollable-p uncontrollable-p :name name)
                  (odo:make-event :uncontrollable-p uncontrollable-p))))))

(defun insert-automaton-into-state-plan! (automaton state-plan guards)
  (let ((odo-type (odo:type automaton)))
    (%insert-automaton-into-state-plan! automaton odo-type state-plan guards)))

(defun make-guarded-constraint (expr guards &key contingent-p annotations)
  ;; TODO: Fix by not ignoring guards.
  (declare (ignore guards))
  (odo:make-constraint expr
                       ;; (if guards
                       ;;     (odo:-> (apply #'odo:odo-and guards) expr)
                       ;;     expr)
                       :contingent-p contingent-p
                       :annotations annotations))

(defgeneric %insert-automaton-into-state-plan! (automaton type state-plan guards))

(defmethod %insert-automaton-into-state-plan! :before (automaton type state-plan guards)
  (when (and ;;(not (typep type 'odo:odo-primitive-location))
             (odo:annotation automaton :rmpl/control-program-placeholder))
    (continue-control-program-expansion! automaton)))

(defmethod %insert-automaton-into-state-plan! (automaton
                                               (type odo:odo-hierarchical-automaton-all)
                                               state-plan
                                               guards)
  (let ((start-event (ensure-event :start automaton))
        (end-event (ensure-event :end automaton)))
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
                                                            (ensure-event :start child-location)
                                                            :lower-bound 0
                                                            :upper-bound 0)
                                       guards))
      (odo:add-constraint! state-plan (make-guarded-constraint
                                       (odo:simple-temporal (ensure-event :end child-location)
                                                            end-event
                                                            :lower-bound 0
                                                            :upper-bound 0)
                                       guards))
      (insert-automaton-into-state-plan! child-location state-plan guards))))

(defmethod %insert-automaton-into-state-plan! (automaton
                                               (type odo:odo-hierarchical-automaton-xor)
                                               state-plan
                                               guards)
  ;; FIXME: Only handles a simple sequence currently
  (let ((start-event (ensure-event :start automaton))
        (end-event (ensure-event :end automaton))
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
                                     (odo:simple-temporal start-event (ensure-event :start entry-location)
                                                          :lower-bound 0
                                                          :upper-bound 0)
                                     guards))

    (let ((visited (make-hash-table :test 'eq))
          (ending-locs nil))
      (labels ((get-next-locs-and-guards (current-loc)
                 (let ((transitions (odo:outgoing-transitions current-loc)))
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
                   (insert-automaton-into-state-plan! loc state-plan guards)
                   (let ((locs-and-guards (get-next-locs-and-guards loc))
                         (previous-event (ensure-event :end loc)))
                     (dolist (loc-and-guard locs-and-guards)
                       (destructuring-bind (next-loc . next-guard)
                           loc-and-guard
                         (let ((guards (if next-guard
                                           (list* (odo:expression next-guard) guards)
                                           guards)))
                           (odo:add-constraint! state-plan (make-guarded-constraint
                                                            (odo:simple-temporal previous-event
                                                                                 (ensure-event
                                                                                  :start next-loc)
                                                                                 :lower-bound 0
                                                                                 :upper-bound 0)
                                                            guards))
                           (chase next-loc guards))))
                     (unless locs-and-guards
                       (push loc ending-locs))))))
        (chase entry-location guards))
      (assert (every (lambda (x) (eql x (first ending-locs))) (rest ending-locs)))
      ;;(format t "~S~%" ending-locs)
      (odo:add-constraint! state-plan (make-guarded-constraint
                                       (odo:simple-temporal (ensure-event :end (first ending-locs))
                                                            end-event
                                                            :lower-bound 0
                                                            :upper-bound 0)
                                       guards)))))

(defmethod %insert-automaton-into-state-plan! (automaton
                                               (type odo:odo-primitive-automaton)
                                               state-plan
                                               guards)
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
                                                        (ensure-event :start automaton)
                                                        (ensure-event :end automaton)
                                                        :lower-bound 0)
                                                       guards)))
        (t
         (let* ((method (odo:annotation automaton :rmpl/primitive-function-method))
                (duration-fun (control-program-method/duration method))
                (requires-fun (control-program-method/requires method))
                (effect-fun (control-program-method/effect method))
                (contingent-p (control-program-method/duration-contingent-p method))
                (start-event (ensure-event :start automaton :name (format nil "+~A::START+" function-name)))
                (end-event (ensure-event :end automaton :uncontrollable-p contingent-p :name (format nil "+~A::END+" function-name)))
                (arg-values (mapcar (lambda (x)
                                      (if (odo:domain-p x)
                                          (odo:value-list x)
                                          (list x)))
                                    args)))
           (flet ((handle-grounded-args (&rest grounded-args)
                    (let ((tc (if duration-fun
                                  (apply duration-fun
                                         start-event
                                         end-event
                                         contingent-p
                                         grounded-args)
                                  (odo:make-constraint
                                   (odo:simple-temporal start-event end-event)
                                   :contingent-p contingent-p)))
                          (guards (append (remove nil
                                                  (mapcar (lambda (var val)
                                                            (when (odo:variable-p var)
                                                              (odo:equal var val)))
                                                          args grounded-args))
                                          guards)))

                      (multiple-value-bind (at-start over-all at-end)
                          (apply (uiop:ensure-function requires-fun) grounded-args)
                        (odo:add-goal-episode! state-plan
                                               (odo:make-episode
                                                :start-event start-event
                                                :end-event end-event
                                                :conditional-p (not (null guards))
                                                :activity-name function-name
                                                :activity-args grounded-args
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
                                                 :start-event start-event
                                                 :end-event end-event
                                                 :conditional-p (not (null guards))
                                                 :activity-name function-name
                                                 :activity-args grounded-args
                                                 :temporal-constraint tc
                                                 :start-constraints at-start
                                                 :end-constraints at-end
                                                 :annotations (when guards
                                                                (list :kirk/guard (apply #'odo:odo-and guards)))))))))
             (if (null arg-values)
                 (handle-grounded-args)
                 (apply #'map-product #'handle-grounded-args arg-values)))))))))

;; ;; FIXME: Need to specially handle primitive locations outside of this function
;; ;; (or change the name of this function)
(defmethod %insert-automaton-into-state-plan! (location
                                               (type odo:odo-primitive-location)
                                               state-plan
                                               guards)
  ;;(assert (null guards))
  (odo:add-constraint! state-plan (make-guarded-constraint
                                   (odo:simple-temporal (ensure-event :start location)
                                                        (ensure-event :end location)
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
                                                          (odo:annotation (odo:argument-value expr
                                                                                              'odo:from)
                                                                          :rmpl/event-needs-resolving))
                                                   (apply #'ensure-event
                                                          (odo:annotation (odo:argument-value expr
                                                                                              'odo:to)
                                                                          :rmpl/event-needs-resolving))
                                                   :lower-bound (odo:argument-value expr 'odo:lower-bound)
                                                   :upper-bound (odo:argument-value expr 'odo:upper-bound))))))))

(defun automaton-to-state-plan (automaton)
  (let ((*event-map* (make-hash-table :test 'equal))
        (start-event (odo:make-event :value 0)))
    (setf (gethash (list :start automaton) *event-map*) start-event)
    (aprog1 (odo:make-state-plan :start-event start-event)
      (insert-automaton-into-state-plan! automaton it nil))))

(defun control-program-to-state-plan (control-program-designator args)
  "Given a control program and a list of arguments to apply it to, return a
state plan representing the evolution of the automaton. Currently cannot handle
recursive control programs."
  (let ((automaton (control-program-automaton control-program-designator args)))
    (values (simplify-state-plan (automaton-to-state-plan automaton)) automaton)))

(defun simplify-state-plan (state-plan)
  (let (equivalent-pairs
        (canonical-events (make-hash-table :test 'eq))
        (eliminated-events (make-hash-table :test 'eq))
        (event-history (make-hash-table :test 'equal))
        out)

    (defun set-event-name-alias (eliminated canon)
      "Real event names from RMPL will match `+CONTROL-PROGRAM-NAME::[START|END]+'. Keep real names above
       all. We create a dict of name aliases that point back to either the original name, or the
       name of any RMPL control programs"
      (multiple-value-bind (current-canon-name in-history-p) (gethash (string canon) event-history)
        (let* ((re "^\\+[(A-Z)|\-]+::((START)|(END))\\+$")
               (eliminated-is-rmpl-p (not (null (cl-ppcre:scan re (string eliminated)))))
               (canon-is-rmpl-p (not (null (cl-ppcre:scan re (string canon)))))
               (already-have-rmpl-p (and in-history-p
                                         (not (null (cl-ppcre:scan re current-canon-name))))))
          ;; (format t "Replacing ~A with ~A. ~A and ~A. ~A~%" (string eliminated) (string canon) (if eliminated-is-rmpl-p "Elim is RMPL" "Elim is not RMPL") (if canon-is-rmpl-p "Canon is RMPL" "Canon is not RMPL~%") (if already-have-rmpl-p "(already have RMPL)" "Haven't gotten RMPL"))
          (cond (eliminated-is-rmpl-p
                 (setf (gethash (string canon) event-history) (string eliminated)))
                (already-have-rmpl-p
                 (setf (gethash (string canon) event-history) current-canon-name))
                (canon-is-rmpl-p
                 (setf (gethash (string canon) event-history) (string canon)))
                (t
                 ;; keep the old name so we can back it out
                 (setf (gethash (string canon) event-history) (string eliminated)))))))

    (defun get-original-name (canon)
      "Given a canonical name, find the original name"
      (multiple-value-bind (name-in-history in-history-p) (gethash (string canon) event-history)
        (if in-history-p
            ;; recurse and see if this name we found has another alias
            (get-original-name name-in-history)
            ;; name is not in history, it must be original
            (string canon))))

    (dolist (c (odo:constraint-list state-plan))
      (let ((expr (odo:expression c)))
        (when (eql (odo:operator expr) 'odo:simple-temporal)
          (let ((from (odo:argument-value expr 'odo:from))
                (to (odo:argument-value expr 'odo:to))
                (lb (odo:argument-value expr 'odo:lower-bound))
                (ub (odo:argument-value expr 'odo:upper-bound)))
            (when (and (numberp lb)
                       (zerop lb)
                       (numberp ub)
                       (zerop ub))
              ;; Put uncontrollable events in the "right" spot. The next chunk
              ;; of the code keeps the right events.
              (cond
                ((and (odo:uncontrollable-p from) (odo:uncontrollable-p to))
                 (error "cannot handle a [0, 0] between two uncontrollable events."))
                ((odo:uncontrollable-p from)
                 (push (cons to from) equivalent-pairs))
                (t
                 (push (cons from to) equivalent-pairs))))))))
    ;; Now go through and collapse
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
                 ;; (format t "~%0 Replacing: ~A with ~A~%" (odo:name (cdr pair)) (odo:name (car pair)))
                 (set-event-name-alias (odo:name (cdr pair)) (odo:name (car pair)))
                 ;; (setf (gethash (car pair) event-history) (cdr pair))
                 )
                (left-eliminated-p
                 (push (cdr pair) (gethash left-canonical canonical-events))
                 (setf (gethash (cdr pair) eliminated-events) left-canonical)
                 ;; (format t "~%1 Replacing: ~A with ~A~%" (odo:name (cdr pair)) (odo:name left-canonical))
                 (set-event-name-alias (odo:name (cdr pair)) (odo:name left-canonical))
                 ;; (setf (gethash left-canonical event-history) (cdr pair))
                 )
                (right-eliminated-p
                 (push (car pair) (gethash right-canonical canonical-events))
                 (setf (gethash (car pair) eliminated-events) right-canonical)
                 ;; (format t "~%2 Replacing: ~A with ~A~%" (odo:name (car pair)) (odo:name right-canonical))
                 (set-event-name-alias (odo:name (car pair)) (odo:name right-canonical))
                 ;; (setf (gethash right-canonical event-history) (car pair))
                 )
                (left-exists-p
                 (push (cdr pair) (gethash (car pair) canonical-events))
                 (setf (gethash (cdr pair) eliminated-events) (car pair))
                 ;; (format t "~%3 Replacing: ~A with ~A~%" (odo:name (cdr pair)) (odo:name (car pair)))
                 (set-event-name-alias (odo:name (cdr pair)) (odo:name (car pair)))
                 ;; (setf (gethash (car pair) event-history) (cdr pair))
                 )
                (t
                 (push (car pair) (gethash (cdr pair) canonical-events))
                 (setf (gethash (car pair) eliminated-events) (cdr pair))
                 ;; (format t "~%4 Replacing: ~A with ~A~%" (odo:name (car pair)) (odo:name (cdr pair)))
                 (set-event-name-alias (odo:name (car pair)) (odo:name (cdr pair)))
                 ;; (setf (gethash (cdr pair) event-history) (car pair))
                 )))))))
    ;; (print (alexandria:hash-table-alist event-history))
    (handler-bind ((style-warning #'muffle-warning))
      (let ((copied-events (make-hash-table :test 'eq)))
        (labels ((reduce-events (ev)
                   (multiple-value-bind (copied-event copied-event-p) (gethash ev copied-events)
                     (cond
                       (copied-event-p
                        (odo:name-update copied-event (get-original-name (odo:name copied-event)))
                        copied-event)
                       ((gethash ev canonical-events)
                        ;; (format t "~% canonical ~A ~%" (odo:name ev))
                        (setf (gethash ev copied-events) (odo:copy ev)))
                       ((gethash ev eliminated-events)
                        ;; (format t "~% eliminated ~A ~%" (odo:name ev))
                        (reduce-events (gethash ev eliminated-events)))))))
          (setf out (odo:copy state-plan :var-map-fun #'reduce-events)))))
    (values canonical-events eliminated-events)
    (dolist (c (odo:constraint-list out))
      (let ((expr (odo:expression c)))
        (when (eql (odo:operator expr) 'odo:simple-temporal)
          (let ((from (odo:argument-value expr 'odo:from))
                (to (odo:argument-value expr 'odo:to)))
            (when (eql from to)
              (odo:remove-constraint! out c))))))

    out))
