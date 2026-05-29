(uiop:define-package #:opsat-v3/constraint-system/simple-propagation
    (:use #:cl
          #:opsat-v3/log
          #:opsat-v3/doc
          #:opsat-v3/conditions
          #:opsat-v3/constraint-system/defs
          #:opsat-v3/constraint-system/simple-propagation-impl
          #:opsat-v3/state-space/defs
          #:opsat-v3/state-space/vars/all
          #:opsat-v3/propagation/props/defs
          #:opsat-v3/propagation/props/cs/itc
          #:opsat-v3/odo/defs
          #:opsat-v3/odo/problem-spec
          #:alexandria
          #:anaphora)
  (:import-from #:odo))

(in-package #:opsat-v3/constraint-system/simple-propagation)

(defsection @opsat-v3/constraint-system/simple-propagation
    (:title "Simple propagation")
  (simple-propagation class)
  (simple-propagation/use-itc-propagator-p (accessor simple-propagation))
  (simple-propagation/use-temporal-network-solver-p (accessor simple-propagation))

  (contains-stc-p function)
  (itc-propagator-can-handle-p function))

(defclass simple-propagation ()
  ((use-itc-propagator-p
    :initarg :use-itc-propagator-p
    :initform t
    :accessor simple-propagation/use-itc-propagator-p
    :documentation "Signals that ITC (v1) will be used as a global propagator
for simple temporal constraints.")
   (use-temporal-network-solver-p
    :initarg :use-temporal-network-solver-p
    :initform nil
    :accessor simple-propagation/use-temporal-network-solver-p
    :documentation "Signals that a temporal network solver will be used in
the consistency checking phase, so the state space's constraint system
should leave temporal constraints untouched and not handle them via
propagation."))
  (:documentation "Contains flags/parameters that describe how a constraint
system should perform propagation.

The default behavior for handling temporal constraints is to use ITC (v1) to
propagate simple temporal constraints. Alternatively, a temporal network
solver may be used to handle them, plus (potentially) other types of temporal
constraints. However, both options may not be used at the same time. (See the
documentation for `MAKE-CSP-SOLVER` for why.) If neither is to be used, then
the constraint system will automatically transform STCs into linear
inequalities, but it can't transform other types of temporal constraints."))

(defun stc-operator-p (expr)
  (and (odo:application-expression-p expr)
       (or (eql 'odo:simple-temporal (odo:operator expr))
           (eql 'odo:soft-simple-temporal (odo:operator expr)))))

(defun stc-reif-operator-p (expr)
  (and (odo:application-expression-p expr)
       (or (eql 'odo:-> (odo:operator expr))
           (eql 'odo:<-> (odo:operator expr)))
       (or (stc-operator-p (odo:argument-value expr 'odo:left))
           (stc-operator-p (odo:argument-value expr 'odo:right)))))

(defun contains-stc-p (constraint)
  (let ((expr (odo:expression constraint)))
    (and (odo:application-expression-p expr)
         (or (stc-operator-p expr)
             (stc-reif-operator-p expr)))))

(defun prob-dur-operator-p (expr)
  (and (odo:application-expression-p expr)
       (eql 'odo:probabilistic-duration (odo:operator expr))))

(defun prob-dur-reif-operator-p (expr)
  (and (odo:application-expression-p expr)
       (or (eql 'odo:-> (odo:operator expr))
           (eql 'odo:<-> (odo:operator expr)))
       (or (prob-dur-operator-p (odo:argument-value expr 'odo:left))
           (prob-dur-operator-p (odo:argument-value expr 'odo:right)))))

(defun itc-propagator-can-handle-p (constraint)
  (let ((expr (odo:expression constraint)))
    (and (odo:application-expression-p expr)
         (not (typep (odo:type constraint) 'odo:contingent-constraint))
         (or (stc-operator-p expr)
             (and (eql 'odo:-> (odo:operator expr))
                  (stc-operator-p (odo:argument-value expr 'odo:right)))))))

(defmethod init-constraint-system ((constraint-system-desc simple-propagation) state-space
                                   canonical-csp var-map-fun)
  ;; First go through all the constraints and separate out the ones with
  ;; simple temporal predicates.
  (let* ((constraints (mapcar (rcurry #'odo:copy
                                      :var-map-fun var-map-fun)
                              (odo:constraint-list canonical-csp)))
         (stcs (remove-if-not (lambda (c)
                                (stc-operator-p (odo:expression c)))
                              constraints))
         (stc-reifs (remove-if-not (lambda (c)
                                     (stc-reif-operator-p (odo:expression c)))
                                   constraints))
         (prob-durs (remove-if-not (lambda (c)
                                     (prob-dur-operator-p (odo:expression c)))
                                   constraints))
         (prob-dur-reifs (remove-if-not (lambda (c)
                                          (prob-dur-reif-operator-p (odo:expression c)))
                                        constraints))
         (non-itc-propagators (remove nil
                                      (mapcar
                                       #'make-propagator
                                         (set-difference (set-difference constraints stcs)
                                                         prob-durs)))))

    ;; Make sure the ITC propagator can actually handle all the constraints
    ;; containing STCs.
    (when (simple-propagation/use-itc-propagator-p constraint-system-desc)
      (unless (and (null prob-durs) (null prob-dur-reifs))
        (error "Sorry, ITC can't handle probabilistic durations"))
      (unless (every #'itc-propagator-can-handle-p (append stcs stc-reifs))
        (error "Sorry, ITC can't handle all the constraints you've asked it to. ~
              Please open an issue on opsat-v3 if one doesn't exist already.")))

    ;; Finally, make the constraint system by creating and posting propagators.
    (aprog1 (init-copying-simple-constraint-system
             state-space
             :hint-number-of-propagators (if (or stcs stc-reifs prob-durs prob-dur-reifs)
                                             (1+ (length non-itc-propagators))
                                             (length non-itc-propagators)))
      ;; Post non-ITC propagators as usual. Note that these include reifs on
      ;; STCs, which are also covered by the ITC propagator. The reif
      ;; propagators will handle the Boolean logic, while the ITC propagator
      ;; will detect and act on the (de)activation of the contained STCs.
      (mapc (curry #'post-propagator! it state-space) non-itc-propagators)
      ;; Post STC-containing constraints to an ITC propagator only if the
      ;; user specified such a propagator should be used.
      (when (and (or stcs stc-reifs)
                 (simple-propagation/use-itc-propagator-p
                  constraint-system-desc))
        (let ((itc-propagator (make-itc-propagator (append stcs stc-reifs))))
          (post-propagator! it state-space itc-propagator)
          ;; Record the ITC propagator's index in the constraint system. This
          ;; allows us to detect later whether an ITC propagator is present.
          ;; (If not, its index is -1.)
          (setf (copying-simple-cs/itc-index it)
                (prop-base/index itc-propagator)))))))
