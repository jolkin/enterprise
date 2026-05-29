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

(defvar *stn-network* (tn:make-simple-temporal-network
                       :opsat-v3/subsolver-network))

(defvar *prev-network* (tn:make-simple-temporal-network :prev-network))

(defun is-stc-equiv (name stc)
  (string= (odo:name stc) name))

;;(defun consistency-checker (state-space)
;;  (consistency-check state-space *stn-network* *prev-network*))

(defun consistency-checker (current-network prev-network state-space)
  "Return CONSISTENT, STATE-SPACE, CONFLICT, OBJECTIVE-VALUE.
   Note that the STN consistency checker does not assign STATE-SPACE.
   The CONFLICT is a list of boolean variables extracted from reif
   constraints in the CSP."
  (let* ((stcs (get-constraints-handled-by-subsolver
                state-space #'stn-consistency-solver-can-handle-p))
         (fresh-network (tn:make-simple-temporal-network
                         :opsat-v3/subsolver-network))
         ;;(constr-hash (tn::constraints-by-id current-network))
         (new-constraints 0)
         (removed-constraints 0)
         (conflicts (process-conflicts state-space))
         relaxation
         (cost 0)
         ;;(start-time (get-internal-real-time))
         suc)
    ;;(break "check stc names")

    (setf prev-network (tn:copy current-network))
    (unless (tn:default-consistency-checker current-network)
      (setf (tn:default-consistency-checker current-network)
            'itc-v2:itc-negative-cycle-detection))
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



     ;; tn:do-constraints (c *stn-network*)
     ;;  ;;(unless (> removed-constraints 0) (break "check remove"))
     ;;  (unless (remove-if-not (alexandria:curry #'is-stc-equiv (tn:name c)) stcs)
     ;;    ;;(break "removing constraint")
     ;;    (incf removed-constraints)
     ;;    (tn:remove-temporal-constraint! *stn-network* (tn:id c))))
    ;; Convert and add STC constraints into a temporal network.
    (iter (for stc in stcs)
          (process-constraint stc fresh-network relaxation)
          (unless (tn:find-temporal-constraint prev-network (odo:name stc))
            (incf new-constraints)
            (process-constraint stc current-network relaxation)))
;;          (unless (> removed-constraints 0)
;;            (break "check stc add ~S" (gethash (odo:name stc) (tn::constraints-by-id *stn-network*) nil)))
          ;;(unless (gethash (odo:name stc) (tn::constraints-by-id *stn-network*) nil)
            ;;(unless (> removed-constraints 0)
            ;;  (break "adding new constraint ~S" constr-hash))
            ;;(incf new-constraints)
          ;;(process-constraint stc *stn-network* relaxation)))
    (tn:do-constraints (c prev-network)
      (unless (tn:find-temporal-constraint fresh-network (tn:id c))
        (when (tn:find-temporal-constraint current-network (tn:id c))
          (incf removed-constraints)
          (tn:remove-temporal-constraint! current-network (tn:id c)))))

    (tn:do-events (ev current-network)
      (unless (tn:find-event fresh-network (tn:id ev))
        (tn:remove-temporal-event! current-network ev)))
    ;;(break "check networks")
    (setf prev-network (tn:copy fresh-network))
    ;;(break "check networks post-set")


    ;;(format t "new-constraints: ~S, removed constraints ~S ~% Set up took ~S~%"
    ;;        new-constraints removed-constraints
    ;;        (/ (float (- (get-internal-real-time) start-time)) internal-time-units-per-second))
    ;;(tn:do-events (ev *stn-network*)
    ;;  (unless (gethash (tn:id ev) (tn::events-by-id fresh-network) nil)
    ;;    (tn:remove-temporal-event! *stn-network* ev)))
    ;; Solve the temporal network.
    ;;(break "check network ~S" *stn-network*)
    ;;(unless (eql (tn:default-consistency-checker *stn-network*) 'itc-v2:itc-negative-cycle-detection)
      ;;(break "setting checker ~S" (tn:default-consistency-checker *stn-network*))
    (setf (tn:default-consistency-checker fresh-network)
          'itc-v2:itc-negative-cycle-detection)
    (multiple-value-bind (consistent conflict)
        (tn:temporal-network-consistent? fresh-network)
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
