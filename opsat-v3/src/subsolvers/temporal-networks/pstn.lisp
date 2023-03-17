(uiop:define-package #:opsat-v3/subsolvers/temporal-networks/pstn
    (:use #:cl
          #:opsat-v3/odo/csp-view
          #:opsat-v3/subsolvers/temporal-networks/common
          #:opsat-v3/subsolvers/temporal-networks/compute-relaxation
          #:opsat-v3/state-space/defs
          #:opsat-v3/odo/problem-spec
          #:anaphora
          #:iterate)
  (:import-from #:temporal-networks)
  (:import-from #:temporal-controllability
                #:temporal-conflict-cycles
                #:negative-cycle-constraints)
  (:import-from #:rubato)
  (:import-from #:chance-constraint)
  (:import-from #:odo)
  (:export #:cc-strong-controllability-checker
           #:cc-dynamic-controllability-checker))

(in-package #:opsat-v3/subsolvers/temporal-networks/pstn)

(defun cc-strong-controllability-checker (state-space)
  (cc-controllability-checker state-space :strong))

(defun cc-dynamic-controllability-checker (state-space)
  (cc-controllability-checker state-space :dynamic))

(defun cc-controllability-checker (state-space controllability-type)
  "Return CONSISTENT, STATE-SPACE, CONFLICT. Analogous to the STN
   consistency checker. CONTROLLABILITY-TYPE needs be to specified
   either as :STRONG or :DYNAMIC."
  (let* ((tcs (get-constraints-handled-by-subsolver
               state-space #'pstn-solver-can-handle-p))
         (cc (get-temporal-chance-constraint state-space))
         (use-relaxation-p (contains-relaxable-constraint-p (append tcs (list cc)))))
    (if use-relaxation-p
        (cc-controllability-checker-with-relaxation state-space controllability-type tcs cc)
        (cc-controllability-checker-without-relaxation state-space controllability-type tcs cc))))

(defun cc-controllability-checker-without-relaxation (state-space controllability-type tcs cc)
  (let* ((network (tn:make-probabilistic-simple-temporal-network
                   :opsat-v3/subsolver-network))
         (compiled-cc (make-instance 'chance-constraint:chance-constraint
                                     :requirements network
                                     :max-prob-violation (odo:failure-probability cc)))
         (uncontrollable-events (make-hash-table :test #'equal)))
    ;; Convert and add STC constraints into a temporal network.
    (iter (for tc in tcs)
          (for contingent-p = (typep (odo:type tc)
                                     'odo:contingent-constraint))
          (let ((res (process-constraint tc network nil
                                         :contingent-p contingent-p
                                         :uncontrollable-events uncontrollable-events)))
            (when (eql res :UNCONTROLLABLE)
              (return-from cc-controllability-checker-without-relaxation (values nil state-space nil)))))
    ;; Solve the temporal network.
    (setf (tn:default-consistency-checker network)
          (ecase controllability-type
            (:strong
             'rubato:static-rubato-checker)
            (:dynamic
             'rubato:dynamic-rubato-checker)))
    (multiple-value-bind (consistent conflict)
        (tn:temporal-network-consistent-with-chance-constraint?
         network compiled-cc)
      ;; TODO: Currently rubato does not return conflicts
      (declare (ignore conflict))
      (values consistent state-space nil))))

(defun cc-controllability-checker-with-relaxation (state-space controllability-type tcs cc)
  (let* ((conflicts (process-conflicts state-space))
         (uncontrollable-events (make-hash-table :test #'equal))
         (network (tn:make-simple-temporal-network-with-uncertainty
                   :opsat-v3/subsolver-network)))
    ;; Optimize for risk allocation and relaxation
    (multiple-value-bind (suc relaxation risk-allocation)
        (compute-continuous-relaxations-with-risk-allocation conflicts tcs cc)
      (unless suc
        ;; Cannot find solution, inconsistent
        (return-from cc-controllability-checker-with-relaxation (values nil state-space nil)))
      ;; Add relaxation and risk allocation information to the state space
      (setf (getf (state-space/annotations state-space) :relaxation)
            relaxation)
      (setf (getf (state-space/annotations state-space) :risk-allocation)
            risk-allocation)
      ;; Convert and add temporal constraints into a temporal network
      (iter (for tc in tcs)
            (for contingent-p = (typep (odo:type tc)
                                       'odo:contingent-constraint))
            (let ((res (process-constraint tc network relaxation
                                           :contingent-p contingent-p
                                           :uncontrollable-events uncontrollable-events
                                           :risk-allocation risk-allocation)))
              (when (eql res :UNCONTROLLABLE)
                (return-from cc-controllability-checker-with-relaxation (values nil state-space nil)))))
      ;; Solve the temporal network
      (setf (tn:default-consistency-checker network)
            (ecase controllability-type
              (:strong
               'temporal-controllability:strong-controllability-checker)
              (:dynamic
               'temporal-controllability:dynamic-controllability-checker)))
      (multiple-value-bind (consistent conflict)
          (tn:temporal-network-consistent? network)
        (let (ss-conflict
              orig-negative-cycles)
          (when conflict
            (ecase controllability-type
              (:dynamic
               (setf orig-negative-cycles
                     (mapcar #'negative-cycle-constraints
                             (temporal-conflict-cycles conflict))))
              (:strong
               (setf orig-negative-cycles (list conflict))))
            (iter (with csp = (make-csp-view-from-state
                               state-space :default-view-type :canonical))
                  (for nc in orig-negative-cycles)
                  (let (negative-cycle)
                    (iter (for c in nc)
                          (for stc-name = (tn:name (first c)))
                          (for bound-type = (second c))
                          (for sign = (third c))
                          (for stc = (odo:get-constraint csp stc-name))
                          (awhen (reif-left stc)
                            (pushnew it ss-conflict))
                          (push (list stc bound-type sign) negative-cycle))
                    (push negative-cycle ss-conflict))))
          (values consistent state-space ss-conflict))))))


(defun pstn-solver-can-handle-p (constraint)
  (let ((expr (odo:expression constraint)))
    (and (odo:application-expression-p expr)
         (or (and (stc-operator-p expr)
                  (not (typep (odo:type constraint)
                              'odo:contingent-constraint)))
             (prob-dur-operator-p expr)
             (and (eql 'odo:-> (odo:operator expr))
                  (or (prob-dur-operator-p (odo:argument-value expr
                                                               'right))
                      (and (stc-operator-p (odo:argument-value expr
                                                               'right))
                           (not (typep (odo:type constraint)
                                       'odo:contingent-constraint)))))))))

(defun get-temporal-chance-constraint (state-space)
  (let* ((spec (state-space/problem-spec state-space))
         (orig-csp (problem-spec/orig-csp spec))
         (temporal-ccs
           (loop :for cc :in (odo:chance-constraint-list orig-csp)
                 :if (typep (odo:type cc) 'odo:temporal-chance-constraint)
                   :collect cc)))
    (unless (= (length temporal-ccs) 1)
      (error "Checking controllability for PSTN requires exactly one temporal chance constraint specification, whereas there is ~A.~%" (length temporal-ccs)))
    (car temporal-ccs)))

(defun contains-relaxable-constraint-p (constraints)
  (loop :for c :in constraints
        :if (or (odo:annotation c :relaxable-p)
                (odo:annotation c :lb-relaxable-p)
                (odo:annotation c :ub-relaxable-p))
          :do (return-from contains-relaxable-constraint-p t))
  nil)
