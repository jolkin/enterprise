(uiop:define-package #:opsat-v3/subsolvers/temporal-networks/stn
    (:use #:cl
          #:opsat-v3/odo/csp-view
          #:opsat-v3/subsolvers/temporal-networks/common
          #:opsat-v3/subsolvers/temporal-networks/compute-relaxation
          #:opsat-v3/state-space/defs
          #:anaphora
          #:iterate)
  (:import-from #:temporal-networks)
  (:import-from #:itc-v2)
  (:import-from #:num-opt)
  (:import-from #:odo)
  (:export #:consistency-checker))

(in-package #:opsat-v3/subsolvers/temporal-networks/stn)

(defun consistency-checker (state-space)
  "Return CONSISTENT, STATE-SPACE, CONFLICT, OBJECTIVE-VALUE.
   Note that the STN consistency checker does not assign STATE-SPACE.
   The CONFLICT is a list of boolean variables extracted from reif
   constraints in the CSP."
  (let* ((stcs (get-constraints-handled-by-subsolver
                state-space #'stn-consistency-solver-can-handle-p))
         (network (tn:make-simple-temporal-network
                   :opsat-v3/subsolver-network))
         (conflicts (process-conflicts state-space))
         relaxation
         (cost 0)
         suc)
    ;; When conflicts exist, find relaxation that resolves the conflicts.
    (if conflicts
        (progn
          (multiple-value-setq (suc relaxation cost)
            (compute-continuous-relaxations conflicts))
          (unless suc
            ;; Cannot find relaxation, inconsistent
            (return-from consistency-checker (values nil state-space nil)))
          ;; Add relaxation information to the state space
          (setf (getf (state-space/annotations state-space) :relaxation)
                relaxation))
        (setf (getf (state-space/annotations state-space) :relaxation)
              nil))
    ;; Convert and add STC constraints into a temporal network.
    (iter (for stc in stcs)
          (process-constraint stc network relaxation))
    ;; Solve the temporal network.
    (setf (tn:default-consistency-checker network)
          'itc-v2:itc-negative-cycle-detection)
    (multiple-value-bind (consistent conflict)
        (tn:temporal-network-consistent? network)
      (let (ss-conflict
            negative-cycle)
        (when conflict
          (iter (with csp = (make-csp-view-from-state
                             state-space :default-view-type :canonical))
                (for c in conflict)
                (for stc-name = (tn:name (first c)))
                (for bound-type = (second c))
                (for stc = (odo:get-constraint csp stc-name))
                (awhen (reif-left stc)
                  (push it ss-conflict))
                (push (list stc bound-type) negative-cycle))
          ;; (format t "Negative cycle: ~A~%" negative-cycle)
          (push negative-cycle ss-conflict))
        (values consistent state-space ss-conflict (- cost))))))

(defun stn-consistency-solver-can-handle-p (constraint)
  (let ((expr (odo:expression constraint)))
    (and (not (typep (odo:type constraint) 'odo:contingent-constraint))
         (odo:application-expression-p expr)
         (or (stc-operator-p expr)
             (and (eql 'odo:-> (odo:operator expr))
                  (stc-operator-p (odo:argument-value expr
                                                              'right)))))))
