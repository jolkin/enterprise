(uiop:define-package #:opsat-v3/subsolvers/temporal-networks/stnu
    (:use #:cl
          #:opsat-v3/odo/csp-view
          #:opsat-v3/subsolvers/temporal-networks/common
          #:opsat-v3/subsolvers/temporal-networks/compute-relaxation
          #:opsat-v3/state-space/defs
          #:anaphora
          #:iterate)
  (:import-from #:temporal-networks)
  (:import-from #:temporal-controllability
                #:temporal-conflict-cycles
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
  (let* ((stcs (get-constraints-handled-by-subsolver
                state-space #'stnu-solver-can-handle-p))
         (network (tn:make-simple-temporal-network-with-uncertainty
                   :opsat-v3/subsolver-network))
         (conflicts (process-conflicts state-space))
         relaxation
         (cost 0)
         suc
         (uncontrollable-events (make-hash-table :test #'equal)))
    ;; When conflicts exist, find relaxation that resolves the conflicts.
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
              (return-from controllability-checker (values nil state-space nil)))))

    ;; this is the first look at the STNU. uncomment for debugging
    ;; (format t "~%~%VDC STNU:~%~%")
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

    ;; Solve the temporal network.
    (setf (tn:default-consistency-checker network)
          (ecase controllability-type
            (:strong
             'temporal-controllability:strong-controllability-checker)
            ;; delay controllability degenerates to dynamic controllability if no delay
            (:dynamic
             'temporal-controllability:delay-controllability-checker)))

    ;; TODO we need better error messages when STNUs are uncontrollable!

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
        (values consistent state-space ss-conflict)))))

(defun stnu-solver-can-handle-p (constraint)
  (let ((expr (odo:expression constraint)))
    (and (odo:application-expression-p expr)
         (or (stc-operator-p expr)
             (and (eql 'odo:-> (odo:operator expr))
                  (stc-operator-p (odo:argument-value expr
                                   'right)))))))
