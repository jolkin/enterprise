(uiop:define-package #:opsat-v3/state-space/copying/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/constraint-system/simple-propagation-impl
          #:opsat-v3/constraint-system/simple-propagation
          #:opsat-v3/constraint-system/defs
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/state-space/defs
          #:opsat-v3/odo/problem-spec
          #:opsat-v3/odo/variables
          #:opsat-v3/odo/propagators
          #:opsat-v3/propagation/props/cs/itc
          #:opsat-v3/propagation/props/defs
          #:anaphora
          #:alexandria))

(in-package #:opsat-v3/state-space/copying/all)

(defsection @opsat-v3-dev/state-space/copying
    (:title "Copying State Space Implementation")
  "This section describes constraint-system's implementation of a copying state
spaces. This implementation uses structures instead of classes for faster
access. Additionally, a state space has one propagation constraint-system (see
`@CS-DEV/CONSTRAINT-SYSTEM`) associated with it."
  (make-copying-state-space-meta function)
  (make-copying-state-space function)
  (copying-state-space/constraint-system function))

(defstruct (copying-state-space-meta (:conc-name copying-state-space-meta/)
                                     (:copier nil))
  (annotations nil :type list)
  (objective-goal
   nil
   :type (member :maximize :minimize :satisfy))
  odo-objective-function
  compiled-objective-function
  problem-spec)

(defstruct (copying-state-space (:conc-name copying-state-space/)
                                (:copier nil))
  (meta
   nil
   :type copying-state-space-meta)
  (var-vector
   nil
   :type vector)
  (new-data-head
   nil
   :type cons)
  (dirty-p
   nil
   :type boolean)
  (need-propagation-p
   nil
   :type boolean)
  (wipeout-p
   nil
   :type boolean)
  (annotations
   nil
   :type list)
  constraint-system)

(defmethod copy-state-space ((ss copying-state-space))
  (let* ((var-vector (make-array (length (copying-state-space/var-vector ss))
                                 :adjustable t :fill-pointer t)))
    (setf var-vector (map-into var-vector #'opsat-v3/copy-variable (copying-state-space/var-vector ss)))
    (aprog1
        (make-copying-state-space :meta (copying-state-space/meta ss)
                                  :var-vector var-vector
                                  :new-data-head (copying-state-space/new-data-head ss)
                                  :dirty-p (copying-state-space/dirty-p ss)
                                  :need-propagation-p (copying-state-space/need-propagation-p ss)
                                  :wipeout-p (copying-state-space/wipeout-p ss)
                                  :annotations (copy-list (copying-state-space/annotations ss)))
      (setf (copying-state-space/constraint-system it)
            (copy-constraint-system (copying-state-space/constraint-system ss) it)))))

(defmethod state-space/get-variable ((ss copying-state-space) var-idx)
  (aref (copying-state-space/var-vector ss) var-idx))

(defmethod state-space/objective-goal ((ss copying-state-space))
  (copying-state-space-meta/objective-goal (copying-state-space/meta ss)))

(defmethod state-space/odo-objective-function ((ss copying-state-space))
  (copying-state-space-meta/odo-objective-function (copying-state-space/meta ss)))

(defmethod state-space/compiled-objective-function ((ss copying-state-space))
  (copying-state-space-meta/compiled-objective-function (copying-state-space/meta ss)))

(defmethod state-space/number-of-variables ((ss copying-state-space))
  (length (copying-state-space/var-vector ss)))

(defmethod state-space/problem-spec ((ss copying-state-space))
  (copying-state-space-meta/problem-spec (copying-state-space/meta ss)))

(defmethod state-space/annotations ((ss copying-state-space))
  (copying-state-space/annotations ss))

(defmethod (setf state-space/annotations) (new-value (ss copying-state-space))
  (setf (copying-state-space/annotations ss) new-value))

(defmethod state-space/dirty-p ((ss copying-state-space))
  (copying-state-space/dirty-p ss))

(defmethod state-space/mark-as-dirty! ((ss copying-state-space))
  (setf (copying-state-space/dirty-p ss) t))

(defmethod state-space/mark-as-clean! ((ss copying-state-space))
  (setf (copying-state-space/dirty-p ss) nil))

(defmethod state-space/need-propagation-p ((ss copying-state-space))
  (copying-state-space/need-propagation-p ss))

(defmethod state-space/mark-as-need-propagation! ((ss copying-state-space))
  (setf (copying-state-space/need-propagation-p ss) t))

(defmethod state-space/mark-as-propagated! ((ss copying-state-space))
  (setf (copying-state-space/need-propagation-p ss) nil))

(defmethod state-space/wipeout-p ((ss copying-state-space))
  (copying-state-space/wipeout-p ss))

(defmethod state-space/mark-wipeout! ((ss copying-state-space))
  (setf (copying-state-space/wipeout-p ss) t))

(defmethod state-space/new-data-head ((ss copying-state-space))
  (copying-state-space/new-data-head ss))

(defmethod (setf state-space/new-data-head) (new-val (ss copying-state-space))
  (setf (copying-state-space/new-data-head ss) new-val))

(defmethod state-space/constraint-system ((ss copying-state-space))
  (copying-state-space/constraint-system ss))

(defmethod propagate! ((ss copying-state-space))
  (state-space/mark-as-propagated! ss)

  (if (cs/propagate! (copying-state-space/constraint-system ss) ss)
      (values ss nil)
      (values ss t)))

(defmethod %state-space/process-new-data! ((data variable-added) (ss copying-state-space))
  "A variable has been added to the problem. We need to expand the
current state to include it."
  (let* ((num-vars (length (copying-state-space/var-vector ss)))
         (opsat-v3-var (make-variable-from-odo-variable (variable-added/var data) num-vars)))
    ;;(break "adding new var ~S with idx ~S" data (variable-added/idx data))
    (assert (= (variable-added/idx data) num-vars) ()
            "Something has gone horribly awry when entering a new variable!")
    (vector-push-extend opsat-v3-var (copying-state-space/var-vector ss) 10)
    (constraint-system/add-new-variable! (copying-state-space/constraint-system ss) opsat-v3-var)))

(defmethod %state-space/process-new-data! ((data constraint-added) (ss copying-state-space))
  (let* ((c (constraint-added/c data))  ;; This should already be canonicalized.
         (spec (state-space/problem-spec ss))
         (constraint-system-desc (problem-spec/constraint-system-desc spec))
         (var-map-ht (problem-spec/var-map spec))
         (var-map-fun (lambda (x)
                        (state-space/get-variable ss
                                                  (gethash (odo:name x) var-map-ht))))
         (constraint (odo:copy c :var-map-fun var-map-fun)))
    ;; Nominally make a propagator out of the copied canonicalized constraint
    ;; and insert it into the constraint system.
    (if (contains-stc-p constraint)
        ;; But handle temporal constraints (including reif'ed ones)
        ;; differently. The fact that a temporal constraint was not
        ;; canonicalized into a linear one means that either the ITC
        ;; propagator or a temporal network subsolver is in use. In the
        ;; former case, the constraint should be added to that propagator. In
        ;; the latter, no propagation on the constraint should happen, but
        ;; instead it will be handled by the consistency checker.
        (when (simple-propagation/use-itc-propagator-p constraint-system-desc)
          (if (itc-propagator-can-handle-p constraint)
              (let* ((cs (state-space/constraint-system ss))
                     (itc-index (copying-simple-cs/itc-index cs)))
                (if (= itc-index -1)
                    ;; There is no ITC propagator yet. Make a new one.
                    (let ((new-prop (make-itc-propagator (list constraint))))
                      (post-propagator! cs ss new-prop)
                      (setf (copying-simple-cs/itc-index cs)
                            (prop-base/index new-prop)))
                    ;; Otherwise add the constraint to the existing propagator.
                    (let ((itc-prop (aref (copying-simple-cs/propagators cs) itc-index)))
                      (add-constraint-to-itc! itc-prop cs ss constraint)
                      (when (eql 'odo:-> (odo:operator (odo:expression constraint)))
                        (let ((prop (make-propagator constraint)))
                          (when prop
                            (post-propagator! (state-space/constraint-system ss) ss prop)))))))
              (error "The ITC propagator can't handle an added constraint. ~
                      Please open an issue on opsat-v3 if one doesn't exist ~
                      already.")))
        ;; If not a temporal constraint, turn it into a propagator.
        (let ((prop (make-propagator constraint)))
          (when prop
            (post-propagator! (state-space/constraint-system ss) ss prop))))))
