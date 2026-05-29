(uiop:define-package #:opsat-v3/odo/csp-view
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/odo/problem-spec
          #:opsat-v3/odo/canonicalize
          #:opsat-v3/odo/variables
          #:opsat-v3/conditions
          #:opsat-v3/state-space/defs
          #:anaphora)
  (:import-from #:odo))

(in-package #:opsat-v3/odo/csp-view)

(defsection @opsat-v3-dev/odo/csp-view (:title "Odo CSP View")
  (make-csp-view-from-state function)
  (csp-view/problem-spec function))

(defstruct (csp-view (:conc-name csp-view/)
                     (:copier nil))
  state-space
  (c-map (make-hash-table :test #'equal))
  (default-view-type :non-canonical)
  (canonical-view nil)
  (non-canonical-view nil))

(defstruct (canonical-view (:conc-name canonical-view/)
                           (:copier nil))
  parent)

(defstruct (non-canonical-view (:conc-name non-canonical-view/)
                               (:copier nil))
  parent)

(defun csp-view/problem-spec (csp-view)
  (state-space/problem-spec (csp-view/state-space csp-view)))

(defun get-default-view (ssv)
  (ecase (csp-view/default-view-type ssv)
    (:non-canonical
     (get-non-canonical-view ssv))
    (:canonical
     (get-canonical-view ssv))))

(defun get-canonical-view (ssv)
  ;;(break "check ssv")
  (aif (csp-view/canonical-view ssv)
       it
       (setf (csp-view/canonical-view ssv)
             (make-canonical-view :parent ssv))))

(defun get-non-canonical-view (ssv)
  ;;(break "check ssv")
  (aif (csp-view/non-canonical-view ssv)
       it
       (setf (csp-view/non-canonical-view ssv)
             (make-non-canonical-view :parent ssv))))

(defun %copy-constraint (view orig-constraint)
  (odo:copy orig-constraint
                :var-map-fun (lambda (var)
                               (odo:state-space-get view (odo:name var)))))

(defun make-csp-view-from-state (state-space &key (default-view-type :non-canonical))
  ;;(let* ((ps-o (problem-spec/orig-csp (state-space/problem-spec state-space)))
  ;;;       (ps-c (problem-spec/canonical-orig-csp (state-space/problem-spec state-space)))
  ;;       (ps (if (eql default-view-type :non-canonical) ps-o ps-c)))
    ;;(break "making new csp view")
    (make-csp-view
     :state-space state-space
     ;;:c-map (csp-c-map ps)
     :default-view-type default-view-type))



;;; Default view

(defmethod odo:state-space-p ((obj csp-view))
  t)

(defmethod odo:csp-p ((view csp-view))
  t)

(defmethod odo:state-space-p ((view csp-view))
  t)

(defmethod odo:csp-state-space ((view csp-view))
  view)

(defmethod odo:state-space-get ((view csp-view) name
                                &optional (missing-error-p t) missing-value)
  (odo:state-space-get (get-default-view view) name missing-error-p missing-value))

(defmethod odo:state-space-iterator ((view csp-view))
  (odo:state-space-iterator (get-default-view view)))

(defmethod odo:get-constraint ((view csp-view) name
                                   &optional (missing-error-p t) missing-value)
  (odo:get-constraint (get-default-view view) name missing-error-p missing-value))

(defmethod odo:constraint-iterator ((view csp-view))
  (odo:constraint-iterator (get-default-view view)))

(defmethod odo:objective-goal ((view csp-view))
  (odo:objective-goal (get-default-view view)))

(defmethod odo:objective-function ((view csp-view))
  (odo:objective-function (get-default-view view)))

(defmethod odo:state-space-add! ((view csp-view) var)
  (odo:state-space-add! (get-default-view view) var))

(defmethod odo:add-constraint! ((view csp-view) c)
  (odo:add-constraint! (get-default-view view) c))

(defmethod odo:annotation ((view csp-view) annotation-name
                               &optional default-value)
  (odo:annotation (get-default-view view) annotation-name default-value))


;;; Canonical view

(defmethod odo:state-space-p ((obj canonical-view))
  t)

(defmethod odo:csp-p ((view canonical-view))
  t)

(defmethod odo:state-space-p ((view canonical-view))
  t)

(defmethod odo:csp-state-space ((view canonical-view))
  view)

(defmethod odo:state-space-get ((view canonical-view) name
                                &optional (missing-error-p t) missing-value)
  (let* ((parent (canonical-view/parent view))
         (ss (csp-view/state-space parent))
         (spec (csp-view/problem-spec parent)))
    (multiple-value-bind (proxied-name exists-p)
        (gethash name (problem-spec/var-map spec))
      (if exists-p
          (state-space/get-variable ss proxied-name)
          (if missing-error-p
              (error 'odo:state-space-error)
              missing-value)))))

(defmethod odo:state-space-iterator ((view canonical-view))
  (let* ((parent (canonical-view/parent view))
         (spec (csp-view/problem-spec parent))
         (canonical-orig-csp (problem-spec/canonical-orig-csp spec))
         (orig-iterator (odo:state-space-iterator canonical-orig-csp)))
    (odo:make-iterator
     :next-fun (lambda ()
                 (odo:state-space-get view
                                      (odo:name
                                       (odo:it-next orig-iterator))))
     :done-fun (lambda ()
                 (odo:it-done orig-iterator)))))

(defmethod odo:get-constraint ((cv canonical-view) name
                               &optional (missing-error-p t) missing-value)
  (let* ((parent (canonical-view/parent cv))
         (spec (csp-view/problem-spec parent))
         (canonical-orig-csp (problem-spec/canonical-orig-csp spec)))
    (multiple-value-bind (constraint exists-p)
        (gethash name (csp-view/c-map parent))
      (if exists-p
          constraint
          (let ((orig-constraint (odo:get-constraint canonical-orig-csp
                                                     name
                                                     missing-error-p
                                                     'missing)))
            (if (eql orig-constraint 'missing)
                (if missing-error-p
                    (error 'odo:csp-error)
                    missing-value)
                (setf (gethash name (csp-view/c-map parent))
                      (%copy-constraint cv orig-constraint))))))))

(defmethod odo:constraint-iterator ((cv canonical-view))
  (let* ((parent (canonical-view/parent cv))
         (spec (csp-view/problem-spec parent))
         (canonical-orig-csp (problem-spec/canonical-orig-csp spec)))
    (let ((orig-iterator (odo:constraint-iterator canonical-orig-csp)))
      (odo:make-iterator
       :next-fun (lambda ()
                   (odo:get-constraint cv (odo:name
                                           (odo:it-next orig-iterator))))
       :done-fun (lambda ()
                   (odo:it-done orig-iterator))))))

(defmethod odo:objective-goal ((cv canonical-view))
  (let* ((parent (canonical-view/parent cv))
         (state-space (csp-view/state-space parent)))
    (state-space/objective-goal state-space)))

(defmethod odo:objective-function ((cv canonical-view))
  (let* ((parent (canonical-view/parent cv))
         (state-space (csp-view/state-space parent)))
    (state-space/compiled-objective-function state-space)))

(defmethod odo:state-space-add! ((view canonical-view) var)
  (let* ((parent (canonical-view/parent view))
         (spec (csp-view/problem-spec parent))
         (canonical-csp (problem-spec/canonical-orig-csp spec))
         (enum-map (odo:annotation canonical-csp :odo-transform/enum-map))
         (canonical-var (canonicalize-variable var enum-map))
         (idx (hash-table-count (problem-spec/var-map spec))))
    ;; Add the canonicalized version of the variable to the canonical
    ;; CSP.
    (odo:state-space-add! canonical-csp canonical-var)

    ;; Figure out what the new index of the variable will be.
    (setf (gethash (odo:name var) (problem-spec/var-map spec)) idx)

    ;; Then tell the spec that the variable has been added.
    (problem-spec/add-data spec (make-variable-added :var canonical-var :idx idx))

    (state-space/mark-as-dirty! (csp-view/state-space parent))
    view))

(defmethod odo:add-constraint! ((view canonical-view) c)
  (let* ((parent (canonical-view/parent view))
         (spec (csp-view/problem-spec parent))
         (canonical-csp (problem-spec/canonical-orig-csp spec))
         (canonical-c)
         (canonical-cs)
         (new-vars)
         (v-idx (hash-table-count (problem-spec/var-map spec))))
    ;; Canonicalize the constraint.
    (multiple-value-setq (canonical-c canonical-cs new-vars)
      (canonicalize-constraint c canonical-csp
                               (problem-spec/constraint-system-desc spec)))
    ;;(break "about to add new vars (canonical): ~S" new-vars)
    ;;(format t "new vars from canonical constraint add ~S~%" new-vars)
    (dolist (v new-vars)
      (odo:state-space-add! canonical-csp v)
      ;; Figure out what the new index of the variable will be.
      (setf (gethash (odo:name v) (problem-spec/var-map spec)) v-idx)
      ;; Then tell the spec that the variable has been added.
      (problem-spec/add-data spec (make-variable-added :var v :idx v-idx))
      (incf v-idx)
      (state-space/mark-as-dirty! (csp-view/state-space parent)))

    (dolist (c (list* canonical-c canonical-cs))
      (odo:add-constraint! canonical-csp c)
      (problem-spec/add-data spec (make-constraint-added :c c))
      (state-space/mark-as-dirty! (csp-view/state-space parent)))
    c))

(defmethod odo:annotation ((view canonical-view) annotation-name &optional default-value)
  (declare (ignore annotation-name default-value))
  (error "Not implemented."))



;;; non-canonical view

(defmethod odo:state-space-p ((obj non-canonical-view))
  t)

(defmethod odo:csp-p ((view non-canonical-view))
  t)

(defmethod odo:state-space-p ((view non-canonical-view))
  t)

(defmethod odo:csp-state-space ((view non-canonical-view))
  view)

(defmethod odo:state-space-get ((view non-canonical-view) name
                                &optional (missing-error-p t) missing-value)
  (let* ((parent (non-canonical-view/parent view))
         (ss (csp-view/state-space parent))
         (spec (csp-view/problem-spec parent))
         (orig-csp (problem-spec/orig-csp spec)))
    (state-space/process-new-data! ss)
    (if (odo:state-space-get orig-csp name nil nil)
        (multiple-value-bind (proxied-name exists-p)
            (gethash name (problem-spec/var-map spec))
          (if exists-p
              (let ((raw-var (state-space/get-variable ss proxied-name)))

                (if (odo:annotation raw-var :odo-transform/enum-map nil)
                    (make-enum-wrapper :var raw-var)
                    raw-var))
              (if missing-error-p
                  (error 'odo:state-space-error)
                  missing-value)))

        (if missing-error-p
            (error 'odo:state-space-error)
            missing-value))))

(defmethod odo:state-space-iterator ((view non-canonical-view))
  (let* ((parent (non-canonical-view/parent view))
         (spec (csp-view/problem-spec parent))
         (orig-csp (problem-spec/orig-csp spec))
         (orig-iterator (odo:state-space-iterator orig-csp)))
    (odo:make-iterator
     :next-fun (lambda ()
                 (odo:state-space-get view
                                      (odo:name
                                       (odo:it-next orig-iterator))))
     :done-fun (lambda ()
                 (odo:it-done orig-iterator)))))

(defmethod odo:get-constraint ((cv non-canonical-view) name
                                   &optional (missing-error-p t) missing-value)
  (let* ((parent (non-canonical-view/parent cv))
         (spec (csp-view/problem-spec parent))
         (orig-csp (problem-spec/orig-csp spec)))
    (multiple-value-bind (constraint exists-p)
        (gethash name (csp-view/c-map parent))
      (if exists-p
          constraint
          (let ((orig-constraint (odo:get-constraint orig-csp
                                                     name
                                                     nil
                                                     'missing)))
            (if (eql orig-constraint 'missing)
                (if missing-error-p
                    (error 'odo:csp-error)
                    missing-value)
                (setf (gethash name (csp-view/c-map parent))
                      (%copy-constraint cv orig-constraint))))))))

(defmethod odo:constraint-iterator ((cv non-canonical-view))
  (let* ((parent (non-canonical-view/parent cv))
         (spec (csp-view/problem-spec parent))
         (orig-csp (problem-spec/orig-csp spec)))
    (let ((orig-iterator (odo:constraint-iterator orig-csp)))
      (odo:make-iterator
       :next-fun (lambda ()
                   (odo:get-constraint cv (odo:name
                                           (odo:it-next orig-iterator))))
       :done-fun (lambda ()
                   (odo:it-done orig-iterator))))))

(defmethod odo:objective-goal ((cv non-canonical-view))
  (let* ((parent (non-canonical-view/parent cv))
         (state-space (csp-view/state-space parent)))
    (state-space/objective-goal state-space)))

(defmethod odo:objective-function ((cv non-canonical-view))
  (let* ((parent (non-canonical-view/parent cv))
         (state-space (csp-view/state-space parent)))
    (state-space/compiled-objective-function state-space)))

(defmethod odo:state-space-add! ((view non-canonical-view) var)
  ;;(break "pre let spec: ~S" (csp-view/problem-spec (non-canonical-view/parent view)))
  ;;(unless (gethash (odo:name var) (problem-spec/var-map (csp-view/problem-spec (non-canonical-view/parent view))))
  (let* ((parent (non-canonical-view/parent view))
         (spec (csp-view/problem-spec parent))
         (orig-csp (problem-spec/orig-csp spec))
         (canonical-csp (problem-spec/canonical-orig-csp spec))
         (enum-map (odo:annotation canonical-csp :odo-transform/enum-map))
         (canonical-var (canonicalize-variable var enum-map))
         (idx (hash-table-count (problem-spec/var-map spec))))
         ;;(in-table (gethash (odo:name var) (problem-spec/var-map spec))))
    ;;(break "adding new variable ~S with idx ~S ~% spec: ~S" var idx spec)
         ;; Add the variable as provided to the original csp.
    ;;(unless in-table
    ;;(when (= idx 290)
    ;;  (break "added 290 var"))
    ;;(format T "adding var ~S at idx ~S~%" var idx)
    (odo:state-space-add! orig-csp var)
    ;; Add the canonicalized version of the variable to the canonical
    ;; CSP.
    (odo:state-space-add! canonical-csp canonical-var)

    ;; Figure out what the new index of the variable will be.
    (setf (gethash (odo:name var) (problem-spec/var-map spec)) idx)

    ;; Then tell the spec that the variable has been added.
    (problem-spec/add-data spec (make-variable-added :var canonical-var :idx idx))
    ;;(break "post add of ~S to spec with idx ~S" canonical-var idx)

    (state-space/mark-as-dirty! (csp-view/state-space parent))
    view))

(defmethod odo:add-constraint! ((view non-canonical-view) c)
  ;; First, copy the constraint into the
  (let* ((parent (non-canonical-view/parent view))
         (spec (csp-view/problem-spec parent))
         (orig-csp (problem-spec/orig-csp spec))
         (canonical-csp (problem-spec/canonical-orig-csp spec))
         (non-canonical-c (odo:copy
                           c
                           :var-map-fun (lambda (var)
                                          (odo:state-space-get orig-csp (odo:name var)))))
         (canonical-c)
         (canonical-cs)
         (new-vars)
         (v-idx (hash-table-count (problem-spec/var-map spec))))
    ;;(when (odo:annotation c :causal-link)
    ;;  (break "adding causal link to non-canon"))
    ;; First, add the constraint into the orig-csp
    (odo:add-constraint! orig-csp non-canonical-c)
    ;; Then, canonicalize the constraint.
    ;;(when (= 33 (hash-table-count (problem-spec/var-map spec)))
    ;;  (step (canonicalize-constraint c canonical-csp
    ;;                                 (problem-spec/constraint-system-desc spec)))
    ;;  (break "out of step"))
    (multiple-value-setq (canonical-c canonical-cs new-vars)
      (canonicalize-constraint c canonical-csp
                               (problem-spec/constraint-system-desc spec)))

    ;;(when (= 34 (hash-table-count (problem-spec/var-map spec)))
    ;;(break "check new vars ~S" new-vars)
    ;;(format t "new vars from non-canonical constraint add: ~S~%" new-vars)
    (dolist (v new-vars)

      (odo:state-space-add! canonical-csp v)
      ;; Figure out what the new index of the variable will be.
      (setf (gethash (odo:name v) (problem-spec/var-map spec)) v-idx)
      ;; Then tell the spec that the variable has been added.
      (problem-spec/add-data spec (make-variable-added :var v :idx v-idx))
      (incf v-idx)
      (state-space/mark-as-dirty! (csp-view/state-space parent)))

    (dolist (c (list* canonical-c canonical-cs))
      (odo:add-constraint! canonical-csp c)
      (problem-spec/add-data spec (make-constraint-added :c c))
      (state-space/mark-as-dirty! (csp-view/state-space parent)))
    non-canonical-c))

(defmethod odo:annotation ((view non-canonical-view) annotation-name &optional default-value)
  (let* ((parent (non-canonical-view/parent view))
         (state-space (csp-view/state-space parent))
         (opsat-annotations (state-space/annotations state-space))
         (spec (csp-view/problem-spec parent))
         (orig-csp (problem-spec/orig-csp spec)))
    (or (getf opsat-annotations annotation-name default-value)
        (odo:annotation orig-csp annotation-name default-value))))
