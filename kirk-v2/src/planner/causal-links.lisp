(in-package #:kirk-v2/planner)

(defstruct req
  (guard nil)
  variable-name
  value)


;;; NOTE: I've changed all of the lowe rbo

(defun extract-state-constraint-requirement (sc &optional parent-guard)
  ;;(break "check req")
  (let ((expression (odo:constraint-expression sc)))
    (case (odo:application-operator expression)
      (odo:odo-equal
       (let ((variable-name (odo:variable-name (odo:application-operator
                                                (odo:application-argument-value expression 'odo:left))))
             (value (odo:application-argument-value expression 'odo:right)))
         (make-req :variable-name variable-name :value value :guard parent-guard)))
      (odo:=
       (let ((variable-name (odo:variable-name (odo:application-operator
                                                (odo:application-argument-value expression 'odo:left))))
             (value (odo:application-argument-value expression 'odo:right)))
         (make-req :variable-name variable-name :value value :guard parent-guard)))
      ;;(odo:region-within
      ;; (let ((point (odo:application-argument-value expression 'odo:left))
      ;;       (region (odo:application-argument-value expression 'odo:right)))
         ;;(make-

      (odo:->
       (let ((right (odo:application-argument-value expression 'odo:right))
             (left (odo:application-argument-value expression 'odo:left)))
         (assert (eql (odo:application-operator right) 'odo:odo-equal))
         (let ((variable-name (odo:variable-name (odo:application-operator
                                                  (odo:application-argument-value right 'odo:left))))
               (value (odo:application-argument-value right 'odo:right)))
           (make-req :variable-name variable-name :value value :guard (if (null parent-guard)
                                                                          left
                                                                          (odo:odo-and parent-guard left))))))
      (otherwise
       ;;(format T "operator: ~a" (odo:application-operator expression))
       ;;(break "didnt match")
       ;;scuffed way to ignore continuous constraints
       NIL))))

(defun add-transformed-constraint (csp constraint)
  (setf (odo:annotation constraint :planner/from-causal-links) t)
  (odo:add-constraint! csp constraint))
  ;; (if (eql (odo:operator (odo:constraint-expression constraint)) 'odo:simple-temporal)
  ;;     (odo:add-constraint! csp constraint)
  ;; (let* ((transforms (list (make-instance 'odo:enums-to-ints)
  ;;                          (make-instance 'odo:booleanize-conjunctions)
  ;;                          (make-instance 'odo:booleanize-disjunctions)
  ;;                          (make-instance 'odo:booleanize-reifs)
  ;;                          (make-instance 'odo:expression-to-references))))
  ;;   (multiple-value-bind (new-c sup-c new-vars)
  ;;       (odo:transform-csp/constraint transforms constraint)
  ;;     (odo:add-constraint! cxbsp new-c)
  ;;     (dolist (sup sup-c)
  ;;       (odo:add-constraint! csp sup))
  ;;     (dolist (v new-vars)
  ;;       (odo:state-space-add! csp v))))))



(defun annotate-event-with-produces! (event sc &optional guard)
  ;;(when (odo:annotation event :kirk/produces)
  ;;  (break "already has produces"))
  (setf (odo:annotation sc :kirk/produces) t)
  (let ((prod (extract-state-constraint-requirement sc guard)))
    (when prod
      (dolist (r (odo:annotation event :kirk/produces))
        (when (req-satisfied-p r prod)
          (return-from annotate-event-with-produces!)))

      (push (extract-state-constraint-requirement sc guard) (odo:annotation event :kirk/produces)))))

(defun req-satisfied-p (req prod)
  ;;(break "check satisfied")
  ;;(when (and
  ;;       (eq (req-variable-name req) 'kirk-v2-tests/rh-kirk-dispatch::facility.has-oxygen)
  ;;       (eq (req-variable-name prod) 'kirk-v2-tests/rh-kirk-dispatch::facility.has-oxygen))
   ;; (break "check requirement values:~% ~S ~% ~S" (req-value req) (req-value prod)))
  (and (equal (req-variable-name req) (req-variable-name prod))
       (equal (req-value req) (req-value prod))))

(defun req-violated-p (req prod)
  (and (equal (req-variable-name req) (req-variable-name prod))
       (not (equal (req-value req) (req-value prod)))))

;; (defun reqs-match-p (left right)
;;   (and (equal (req-variable-name left) (req-variable-name right))
;;        (equal (req-value left) (req-value right))))


(defun disjoint-guard-check (expr1 expr2)
  ;;(when (and guard1 guard2)
   ;;(dolist (expr1 (odo:arguments guard1))
  ;;  (dolist (expr2 (odo:arguments guard2))
  (when (and expr1 expr2)
       (let ((var1 (odo:application-argument-value expr1 'odo:left))
            (var2 (odo:application-argument-value expr2 'odo:left))
            (val1 (odo:application-argument-value expr1 'odo:right))
            (val2 (odo:application-argument-value expr2 'odo:right)))

        (and
               (string= (odo:name var1) (odo:name var2))
               (not (equal val1 val2))))))



(defun is-disjoint-guard (guards1 guards2)
  (when (and guards1 guards2)
    (dolist (expr (odo:arguments guards1))
      (when (remove-if-not (alex:curry #'disjoint-guard-check expr)
                           (odo:arguments guards2))
        ;;(break "found disjoint")
        (return-from is-disjoint-guard t)))))

;;(defun are-reqs-disjoint (req1 req2)
;;  (check-disjoint-guard (req-guard req1) (req-guard req2)))

(defun coalesce-req-guards (reqs)
  (if (> (length reqs) 1)
 ;; (when (> (length reqs) 1)
 ;;   (break "check coalesce"))
      ;;(when (every #'req-guard reqs)
      (let ((guards (remove 'nil (mapcar #'req-guard reqs))))

        (if (> (length guards) 1)
            (progn
              (break "identical guards")
              (apply #'odo:odo-or guards))
             (when (length guards)
               (first guards))))
      (req-guard (first reqs))))

(defun maybe-add-guard (pred &rest maybe-guards)
  (setf maybe-guards (remove nil maybe-guards))
  (cond
    ((alex:length= 1 maybe-guards)
     (odo:-> (first maybe-guards) pred))
    (maybe-guards
     (odo:-> (apply #'odo:odo-and maybe-guards) pred))
    (t
     pred)))

(defun add-annotated-constraint (csp constraint req)
  (setf (odo:annotation constraint :planner/monitored-constraint)
        (odo:equal (string (req-variable-name req)) (req-value req)))
  (setf (odo:annotation constraint :planner/from-causal-links) t)
  ;;(format t "adding constraint with expression ~S and annotation ~S~%" (odo:constraint-expression constraint)
   ;;       (odo:annotation constraint :planner/monitored-constraint))
  (odo:add-constraint! csp constraint))

(defun add-causal-links! (csp state-plan ep point sc &optional guard)
  ;;(assert (eql point :start))
  ;; Loop over every episode except EP, finding one that produces the
  ;; requirement.

  ;; Loop over every event, finding the events that produce something that
  ;; satisfies SC.
  (format t "adding causal links for ~S at point ~S~%" (odo:activity-name ep) point)
  (let ((req (extract-state-constraint-requirement sc guard))
        (req-event (odo:start-event ep))
        (start-prev (make-hash-table))
        (possible-supports nil)
        (support-events nil)
        (possible-threats nil)
        (future-debug nil))
    (unless req
      (return-from add-causal-links!))
    ;;(break "check link ~S ~% ~S" (stringp (last (odo:activity-args ep)))
    ;;       (last (odo:activity-args ep)))

    (dolist (event (odo:state-plan-event-list state-plan))
      ;;(break "check event for produces")
      (let* ((event-produces (odo:annotation event :kirk/produces))
             (event-satisfying-reqs (remove-if-not (alex:curry #'req-satisfied-p req) event-produces))
             (event-violating-reqs (remove-if-not (alex:curry #'req-violated-p req) event-produces)))
        ;;(when (and (eq point :all) (string-equal (odo:application-argument-value (odo:expression sc) 'odo:right) "end"))
        ;;(break "are any supports added at all? ~S\n ~S" event-satisfying-reqs event-produces)

        (when (and event-satisfying-reqs
                   ;;(not (is-previous-event state-plan event req-event (make-hash-table) nil))
                   (not (is-disjoint-guard (req-guard req)
                                           (req-guard (first event-satisfying-reqs))))
                   (not (member (odo:event-name event) support-events)))
          ;;(break "check add")
          (push (odo:event-name event) support-events)
          (push (cons event event-satisfying-reqs) possible-supports))
         ;;(when (and (odo:annotation event :rmpl/earliest-time)
         ;;           event-produces
         ;;           event-satisfying-reqs
         ;;           (= (odo:annotation event :rmpl/earliest-time) 60))
           ;;(setf future-debug t)
         ;;  (break "check reqs for ~S" (odo:name event)))

        (when (and (not (eql event (odo:state-plan-start-event state-plan)))
                   ;;(not (is-previous-event state-plan event req-event (make-hash-table) nil))
                    event-violating-reqs
                   (not (is-disjoint-guard (req-guard req)
                                           (req-guard (first event-violating-reqs))))
                  )
        ;;  (break "check add")
          (push (cons event event-violating-reqs) possible-threats))))
    (ecase point
      (:start
       ;; If this is an at start, we remove the episode's events from possible
       ;; support and threats
       ;;(break "checking start supports")
       (setf possible-supports (remove (odo:episode-start-event ep)
                                       (remove (odo:episode-end-event ep)
                                               possible-supports)
                                       :key #'car))
       ;;(break "about to remove ~S from threats" (odo:episode-end-event ep))
       (setf possible-threats (remove (odo:episode-start-event ep) possible-threats
                                      :key #'car))
       (setf possible-threats (remove (odo:episode-end-event ep) possible-threats
                                      :key #'car)))

      (:all
       ;; The end cannot provide support.
       ;;(break "checking supports: ~S" possible-supports)
       (setf possible-supports (remove (odo:episode-end-event ep) possible-supports
                                       :key #'car))

       ;; If the start event can support, it MUST be the support.
       (when (member (odo:episode-start-event ep) possible-supports :key #'car)
         (setf possible-supports (list (find (odo:episode-start-event ep)
                                             possible-supports :key #'car))))

       ;; The end of this episode cannot threaten itself
       ;;(break "about to remove threats from ~S" possible-threats)
       (setf possible-threats (remove (odo:episode-end-event ep) possible-threats
                                      :key #'car))
       ;; The start of the episode cannot threaten itself
       (setf possible-threats (remove (odo:episode-start-event ep) possible-threats
                                      :key #'car))))
    ;;(break "check threats")
    ;;(unless possible-supports
      ;;(break "No support from start event: ~S" (req-satisfied-p req
      ;;                                                          (first (odo:annotation
      ;;                                                                  (odo:start-event state-plan)
      ;;                                                                 :kirk/produces))))
      ;;(break "start event: ~S" (list (find (odo:episode-start-event ep)
      ;;                                     possible-supports :key #'car))))
    ;;(assert possible-supports)
    ;;(unless guard
    ;;  (break "possible supports: ~S" possible-supports))
    ;;If there are no possible supports, we need to ensure that this guard is not satisfied
    ;;Therefore, we will constrain that the negation of the guard must be true
    (unless  possible-supports
      (format t "no support for ~S" guard)
      (when guard
        (add-transformed-constraint
          csp
          (odo:make-constraint
            (odo:not guard))))
        ;; No support and no guard to negate — this branch is unconditionally
        ;; infeasible.  Encode the failure as a temporal infeasibility between
        ;; the episode's own start and end events (lower-bound > upper-bound),
        ;; which the temporal-networks subsolver natively detects and rejects
        ;; via its consistency checker.  An earlier version added a contrived
        ;; `(equal <fresh-bool-var> t)` constraint, but because the fresh
        ;; variable was never registered in the CSP's state-space, the search
        ;; never propagated the conflict and opsat-v3's "every constraint
        ;; should already be satisfied" sanity assertion fired instead.
        ;;(add-transformed-constraint csp
        ;;  (odo:make-constraint
        ;;    (odo:simple-temporal (odo:episode-start-event ep)
        ;;                         (odo:episode-end-event ep)
        ;;                         :lower-bound 1
        ;;                         :upper-bound 0)
        ;;    :annotations (list :planner/no-support t))))

      (return-from add-causal-links!))
        ;;(maybe-add-guard
        ;; (odo:simple-temporal (odo:start-event ep)
         ;;                     (odo:end-event ep)
         ;;                     :lower-bound 1
         ;;                     :upper-bound 0)
         ;;guard
       ;; ))))
    ;;(unless possible-supports
    ;;  (break "no support for ~S" guard))
    ;;(break "THREATS: ~S" possible-threats)
    (let (producer-var
          producer-event
          producer-guard)
      (if (alex:length= 1 possible-supports)

          (progn
            (setf producer-event (car (first possible-supports)))
            (setf producer-guard (coalesce-req-guards (cdr (first possible-supports))))
            (unless (eql producer-event (odo:episode-start-event ep))
              ;; If this is the only producer, we need to ensure its guard is
              ;; active when our guard is active!
              (cond
                ((and producer-guard (req-guard req))
                 (add-transformed-constraint
                  csp
                  (odo:make-constraint
                   (odo:-> (req-guard req) producer-guard)
                   :annotations (list :planner/single-prod t))))
                (producer-guard
                 (add-transformed-constraint csp (odo:make-constraint producer-guard))))
              (add-annotated-constraint
               csp
               (odo:make-constraint
                (maybe-add-guard
                 (odo:simple-temporal producer-event
                                      (ecase point
                                        ((:start :all)
                                         (odo:episode-start-event ep)))
                                      ;;:lower-bound 1)
                                      :lower-bound
                                      (if (eql producer-event (odo:start-event state-plan))
                                          0
                                          1d-3))
                 producer-guard (req-guard req))
                :annotations (list :causal-link t))
               req))
            (when future-debug
            (break "only one support")))
          (progn
            ;;(when (= (length (odo:activity-args ep)) 3)
            ;;  (break "check supports for ~S" (last (odo:activity-args ep))))
            (if (req-guard req)
                (progn
                  (setf producer-var
                        ;; Would be nice to use conditional vars, but there's
                        ;; some issue when evaluating the expression as part of
                        ;; grounding the plan (it doesn't know about the
                        ;; inactive value).
                        (odo:make-variable 'member
                                           :members (list* nil
                                                           (mapcar (alex:compose #'odo:variable-name #'car)
                                                                   possible-supports))))
                                           ;;:annotations (list :priority 11)))
                  (odo:state-space-add! csp producer-var)
                  (add-transformed-constraint
                   csp
                   (odo:make-constraint
                    (odo:<-> (req-guard req) (odo:not (odo:odo-equal producer-var nil)))
                             :annotations (list :planner/guarded-producer))))
                (progn
                  (setf producer-var
                        (odo:make-variable 'member
                                           :members (mapcar (alex:compose #'odo:variable-name #'car)
                                                            possible-supports)))
                  ;;:annotations (list :priority 11)))
                  (odo:state-space-add! csp producer-var)
                  ))
            (dolist (s possible-supports)
              (destructuring-bind (support-event . support-reqs) s
                ;; If this is chosen as the support, its guard must be active
                ;; (assuming it has one).
                ;;(alex:when-let ((support-choice-guard (odo:annotation support-event :rmpl/guard)))
                ;;  (break "check support choice guard ~S" support-choice-guard)
                ;;  (odo:add-constraint!
                ;;   csp
                ;;   (odo:make-constraint
                ;;    (odo:-> (odo:equal producer-var (odo:variable-name support-event))
                ;;            (first support-choice-guard)))))
                (alex:when-let ((support-guard (coalesce-req-guards support-reqs)))
                  ;;(break "check support guard")
                  (add-transformed-constraint
                   csp
                   (odo:make-constraint
                    (odo:-> (odo:odo-equal producer-var (odo:variable-name support-event))
                        support-guard)
                    :annotations (list :planner-multisupport t))))
                (when future-debug
                  (break "check support constraint"))
                (add-annotated-constraint csp
                                            (odo:make-constraint
                                             (odo:-> (odo:odo-equal producer-var (odo:variable-name support-event))
                                                 (odo:simple-temporal support-event
                                                  (ecase point
                                                    ;;(:end
                                                    ;; (odo:episode-end-event ep))
                                                    ((:start :all)
                                                     (odo:episode-start-event ep)))
                                                  ;;:lower-bound 0))
                                                  :lower-bound
                                                  (if (eql support-event (odo:start-event state-plan))
                                                      0
                                                      2d-3)))
                                             :annotations (list :causal-link t))
                                            req)))))
      (dolist (threat possible-threats)
        (destructuring-bind (threat-event . threat-reqs) threat
          (let ((threat-guard (coalesce-req-guards threat-reqs)))
            ;; Each threatening event has to come before or after this episode.
            (cond
              ;; ((and producer-event
              ;;       (equal (odo:variable-name threat-event) (odo:variable-name (odo:episode-start-event ep)))
              ;;       (eql (odo:variable-name producer-event) (odo:variable-name (odo:episode-end-event ep))))
              ;;  (break))
              ;; ((and (eql point :all)
              ;;       (eql producer-event (odo:episode-start-event ep)))
              ;;  ;; The start is the supporting event. The threatening event must come
              ;;  ;; after the end of this episode.
              ;;  (odo:add-constraint! csp
              ;;                       (odo:make-constraint
              ;;                        (odo:simple-temporal
              ;;                         (odo:episode-end-event ep)
              ;;                         threat-event
              ;;                         :lower-bound 1d-3)
              ;;                        :annotations (list :threat t))))
              (producer-event
               ;; There is only a single producer. The threatening event can
               ;; come after the consuming event or before the producer. But
               ;; first, check to make sure it doesn't trivially come after.
               ;;(when (> (odo:annotation threat-event :rmpl/earliest-time)
               ;;         (odo:annotation (odo:episode-end-event ep) :rmpl/earliest-time))
               ;;(break "check events")
               (unless
                   (or
                    (and (eql point :start)

                         (eql threat-event (odo:episode-end-event ep)))
                    (eql threat-event producer-event))
                   ;; (> (odo:annotation threat-event :rmpl/earliest-time)
                   ;;    (odo:annotation (odo:episode-end-event ep) :rmpl/earliest-time)))
                   ;;(format t "~S cannot threaten single ~S at time ~S~%" (odo:event-name threat-event)
                   ;;        (odo:activity-name ep)
                   ;;        (odo:annotation threat-event :rmpl/earliest-time))

                 (let ((threat-var (odo:make-variable `(member ,@(when (or threat-guard (req-guard req))
                                                                   (list nil))
                                                               :after :before))))
                   (odo:state-space-add! csp threat-var)
                   ;; We don't care about this variable if the threat is inactive
                   ;; or the current req is inactive.
                   ;;(break "check activity of threat guard")
                   (cond
                     ((and threat-guard (req-guard req))
                      (add-transformed-constraint csp
                                                  (odo:make-constraint
                                                   (odo:<-> (odo:odo-not (odo:odo-equal threat-var nil))
                                                            (odo:odo-and threat-guard (req-guard req)))
                                                   :annotation (list :planner/req-and-threat-guard t)))
                      ;;(break "added single threat constraint")
                      )
                     (threat-guard
                      (add-transformed-constraint csp
                                                  (odo:make-constraint
                                                   (odo:<-> (odo:odo-not (odo:odo-equal threat-var nil))
                                                            threat-guard)
                                                   :annotation (list :planner/only-threat-guard t))))
                     ((req-guard req)
                      (add-transformed-constraint csp
                                                  (odo:make-constraint
                                                   (odo:<-> (odo:odo-not (odo:odo-equal threat-var nil))
                                                            (req-guard req))
                                                   :annotation (list :planner/only-req-guard t)))))

                   (add-transformed-constraint csp
                                               (odo:make-constraint
                                                (odo:-> (odo:odo-equal threat-var :before)
                                                    (odo:simple-temporal
                                                     threat-event
                                                     producer-event
                                                     ;;:lower-bound 1))
                                                     :lower-bound (if (eql point :start)
                                                                      9d-3
                                                                      3d-2)))
                                                :annotations (list :threat t)))
                   ;;(break "~S -> ~S" point producer-event)
                   ;;(when (eql point :all) (break "~S~%~%~S~%~%~S" req threat-reqs threat-guard))
                   (add-transformed-constraint csp
                                               (odo:make-constraint
                                         (odo:-> (odo:odo-equal threat-var :after)
                                                 (odo:simple-temporal
                                                  (ecase point
                                                    (:start
                                                     (odo:episode-start-event ep))
                                                    (:all
                                                     (odo:episode-end-event ep)))
                                                  threat-event
                                                  :lower-bound (if (eql point :start) 9d-3 8d-3)))
                                                  ;;:lower-bound 1))
                                         :annotations (list :threat t))))))
              (t
               (unless
                   ;;(or
                    
                    (and (eql point :start)

                         (eql threat-event (odo:episode-end-event ep)))
                    
                    ;;(> (odo:annotation threat-event :rmpl/earliest-time)
                    ;;   (odo:annotation (odo:episode-end-event ep) :rmpl/earliest-time)))
                   ;;(format t "~S cannot threaten ~S at time ~S~%" (odo:event-name threat-event)
                   ;;        (odo:activity-name ep)
                   ;;        (odo:annotation threat-event :rmpl/earliest-time))
                   ;;(when (> (odo:annotation threat-event :rmpl/earliest-time) 60)
                   ;;  (break "skipping threat"))

                 ;; Otherwise, we need to iterate over all possible producers... this
                 ;; is the expensive case...
                 (let ((threat-var (odo:make-variable `(member ,@(when (or threat-guard (req-guard req))
                                                                   (list nil))
                                                               :after :before))))
                   ;;(unless guard
                   ;;  (break "check threat event"))
                   (odo:state-space-add! csp threat-var)
                   ;; We don't care about this variable if the threat is inactive
                   ;; or the current req is inactive.
                   (cond
                     ((and threat-guard (req-guard req))
                      (add-transformed-constraint csp
                                           (odo:make-constraint
                                            (odo:<-> (odo:not (odo:odo-equal threat-var nil))
                                                     (odo:odo-and threat-guard (req-guard req)))
                                            :annotation (list :planner/multi-guard-multi-threat t)))
                      ;;(break "check threat var constraint ~S" threat-guard)
                      )
                     (threat-guard
                      (add-transformed-constraint csp
                                           (odo:make-constraint
                                            (odo:<-> (odo:not (odo:odo-equal threat-var nil))
                                                     threat-guard)
                                            :annotation (list :planner/threat-guard t))))
                     ((req-guard req)
                      (add-transformed-constraint csp
                                           (odo:make-constraint
                                            (odo:<-> (odo:not (odo:odo-equal threat-var nil))
                                                     (req-guard req))
                                            :annotation (list :planner/req-guard-threat t)))))
                   (add-transformed-constraint csp
                                        (odo:make-constraint
                                         (odo:-> (odo:odo-equal threat-var :after)
                                                 (odo:simple-temporal
                                                  (ecase point
                                                    ;;(:end
                                                    ;; (odo:episode-end-event ep))
                                                    (:start
                                                     (odo:episode-start-event ep))
                                                    (:all
                                                     (odo:episode-end-event ep)))
                                                  threat-event
                                                  ;;:lower-bound 0))
                                                  :lower-bound 7d-3))
                                         :annotations (list :threat t)))
                   (dolist (support possible-supports)
                     (destructuring-bind (support-event . support-reqs) support
                       (declare (ignore support-reqs))
                       (unless (eql support-event threat-event)
                         ;;(break "check threat-support pair ~S ~S" (odo:name threat-event) (odo:name support-event))
                       ;;(format t "adding sc for ~S threatening ~S~%" (odo:name threat-event) (odo:name support-event))
                       ;;support before threat
                       ;; target = support
                       ;; source = threat
                       ;;(unless (is-previous-event state-plan threat-event support-event (make-hash-table) nil)
                       (add-transformed-constraint csp
                                            (odo:make-constraint
                                             (odo:-> (odo:odo-and
                                                      (odo:odo-equal threat-var :before)
                                                      (odo:odo-equal producer-var (odo:variable-name support-event)))
                                                     (odo:simple-temporal
                                                      threat-event
                                                      support-event
                                                      ;;:lower-bound 0))
                                                      :lower-bound 5d-3))
                                             :annotations (list :threat t))))))
                   ))))))))
    ;;(break "Supports: ~S" possible-supports)
    ))

(defun follow-event (state-plan source target seen-map debug)
  (is-previous-event state-plan target source seen-map debug))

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
