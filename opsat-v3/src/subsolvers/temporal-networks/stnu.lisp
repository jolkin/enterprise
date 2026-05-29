(uiop:define-package #:opsat-v3/subsolvers/temporal-networks/stnu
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
                #:temporal-conflict-explanation
                #:negative-cycle-constraints)
  (:import-from #:odo)
  (:export #:strong-controllability-checker
           #:dynamic-controllability-checker))

(in-package #:opsat-v3/subsolvers/temporal-networks/stnu)

(defun strong-controllability-checker (state-space)
  (controllability-checker state-space :strong))

(defun dynamic-controllability-checker (state-space)
  (controllability-checker state-space :dynamic))



(defun controllability-checker (state-space controllability-type)
  "Return CONSISTENT, STATE-SPACE, CONFLICT. Analogous to the STN
   consistency checker. CONTROLLABILITY-TYPE needs be to specified
   either as :STRONG or :DYNAMIC."
  (let* ((stcs (time (get-constraints-handled-by-subsolver
                state-space #'stnu-solver-can-handle-p)))
         (network (tn:make-simple-temporal-network-with-uncertainty
                   :opsat-v3/subsolver-network))
         (conflicts (process-conflicts state-space))
         relaxation
         (cost 0)
         ;;(start-time (get-internal-real-time))
         suc
         (uncontrollable-events (make-hash-table :test #'equal)))
    ;; When conflicts exist, find relaxation that resolves the conflicts.
    ;;(format t "^^^ get constraint time ~%")
    ;;(break "check network sizes")
    (if conflicts
        (progn
          (multiple-value-setq (suc relaxation cost)
            (compute-continuous-relaxations conflicts))
          (unless suc
            ;; Cannot find relaxation, inconsistent
            (return-from controllability-checker (values nil state-space nil)))
          ;; Add relaxation information to the state space
          (setf (getf (state-space/annotations state-space) :relaxation)
                relaxation))
        (setf (getf (state-space/annotations state-space) :relaxation)
              nil))
    ;; Convert and add STC constraints into a temporal network.
    (iter (for stc in stcs)
          (for contingent-p = (typep (odo:type stc)
                                     'odo:contingent-constraint))
          (let ((res (process-constraint stc network relaxation
                                         :contingent-p contingent-p
                                         :uncontrollable-events uncontrollable-events)))

            (when (eql res :UNCONTROLLABLE)
              (break "check res")
              (return-from controllability-checker (values nil state-space nil)))))

    ;;(format t "network-setup time ~S~%"  (float (/ (- (get-internal-real-time) start-time) internal-time-units-per-second)))
    ;;(break "check stcs")
    ;; this is the first look at the STNU. uncomment for debugging
    ;;(format t "~%~%VDC STNU:~%~%")
    ;; (tn:do-constraints (constraint network)
    ;;   (format t "~A ~A ~A  [~A, ~A] ~A~%"
    ;;           (tn:name (tn:from-event constraint))
    ;;           (if (tn:controllable? (tn:to-event constraint)) "->" "=>")
    ;;           (tn:name (tn:to-event constraint))
    ;;           (tn:lower-bound constraint)
    ;;           (tn:upper-bound constraint)
    ;;           (if (tn:controllable? (tn:to-event constraint))
    ;;               " "
    ;;               (format nil "γ=[~A,~A]" (tn:min-observation-delay constraint) (tn:max-observation-delay constraint)))))
    ;;(break "in stnu")

    ;; Solve the temporal network.
    ;;(when (> (hash-table-count (tn::constraints-by-id network)) 205)
    (let* ((generated-plans-dir (or (uiop:getenv "GENERATED_PLANS_DIR")
                                    "/app/generated_plans"))
           (timestamp (multiple-value-bind (sec min hr day mon yr)
                          (decode-universal-time (get-universal-time))
                        (format nil "~4,'0D~2,'0D~2,'0D_~2,'0D~2,'0D~2,'0D"
                                yr mon day hr min sec)))
           (pdf-path (format nil "~A/~A_stnu_checker.pdf"
                             (string-right-trim "/" generated-plans-dir)
                             timestamp)))
      (ensure-directories-exist pdf-path)
      ;;(tn:dot-visualize network pdf-path :format :pdf)
      )
    ;;(break "check network size")
    ;;(format t "network nodes: ~S | constraints: ~S~%"
    ;;        (hash-table-count (tn::events-by-id network))
    ;;        (hash-table-count (tn::constraints-by-id network)))
    (setf (tn:default-consistency-checker network)
          (ecase controllability-type
            (:strong
             'temporal-controllability:strong-controllability-checker)
            ;; delay controllability degenerates to dynamic controllability if no delay
            (:dynamic
             ;;'itc-v2:itc-negative-cycle-detection)))
             'temporal-controllability:delay-controllability-checker)))

    ;; TODO we need better error messages when STNUs are uncontrollable!
    (let ((checker-start (get-internal-real-time)))
    (multiple-value-bind (consistent conflict)
        (tn:temporal-network-consistent? network)
      (let (ss-conflict
            orig-negative-cycles)
        ;;(break "check network size")

        (format t "checker run time ~S~%"  (float (/ (- (get-internal-real-time) checker-start) internal-time-units-per-second)))

        (when conflict
          ;;(format t "conflict explanation: ~S~%" (temporal-conflict-explanation conflict))
          ;;(when (> (hash-table-count (tn::constraints-by-id network)) 205)
          ;;(break "check explanation")

          (ecase controllability-type
            (:dynamic
             (setf orig-negative-cycles
                   (mapcar #'negative-cycle-constraints
                           (temporal-conflict-cycles conflict))))
          (:strong
           (setf orig-negative-cycles (list conflict))))
          ;;(break "check conflict")
          (iter (with csp = ;;(problem-spec/canonical-orig-csp (state-space/problem-spec state-space)))v
                      (make-csp-view-from-state
                       state-space :default-view-type :canonical))
                ;;(break "check csp c-map")
                (for nc in orig-negative-cycles)
                (let (negative-cycle)
                  (iter (for c in nc)
                        (for stc-name = (tn:name (first c)))
                        (for bound-type = (second c))
                        (for sign = (third c))
                        (for stc = (odo:get-constraint csp stc-name))

                        (awhen (reif-left stc)
                          ;;(break "check it ~S" (odo:assigned-p it))
                          (pushnew it ss-conflict))
                        (push (list stc bound-type sign) negative-cycle))
                  (push negative-cycle ss-conflict))))
        (values consistent state-space ss-conflict))))))

(defun stnu-solver-can-handle-p (constraint)
  (let ((expr (odo:expression constraint)))
    ;;(when (eql 'odo:-> (odo:operator expr))
    ;;  (assert (every #'odo:assigned-p (odo:scope expr)))) ;;(odo:scope (odo:argument-value expr 'left)))))
    (and (odo:application-expression-p expr)
         (or (stc-operator-p expr)
             (and (eql 'odo:-> (odo:operator expr))
                  (stc-operator-p (odo:argument-value expr
                                   'right)))))))
