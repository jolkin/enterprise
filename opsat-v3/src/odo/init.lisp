(uiop:define-package #:opsat-v3/odo/init
    (:use #:cl
          #:opsat-v3/doc
          #:odo/impl
          #:opsat-v3/constraint-system/defs
          #:opsat-v3/odo/odo-impl
          #:opsat-v3/odo/canonicalize
          #:opsat-v3/odo/propagators
          #:opsat-v3/state-space/copying/all
          #:opsat-v3/state-space/all
          #:opsat-v3/odo/csp-view
          #:opsat-v3/odo/variables
          #:opsat-v3/odo/problem-spec
          #:opsat-v3/odo/relaxation
          #:opsat-v3/propagation/all
          #:alexandria)
  (:import-from #:odo))

(in-package #:opsat-v3/odo/init)

(defsection @opsat-v3-dev/odo/init (:title "Odo init")
  (init-constraint-system-from-odo function))

(defun build-constraint-system (constraint-system-desc
                                state-space
                                canonical-csp
                                var-idx-map)
  (flet ((map-fun (var)
           (state-space/get-variable state-space (gethash var var-idx-map))))
    (init-constraint-system constraint-system-desc
                            state-space
                            canonical-csp
                            #'map-fun)))

(defun make-variable-objective-function (var-idx minimize-p)
  (if minimize-p
      (compile nil
               (lambda (ss)
                 (odo:min-val (state-space/get-variable ss
                                                        var-idx))))
      (compile nil
               (lambda (ss)
                 (- (odo:max-val (state-space/get-variable ss
                                                           var-idx)))))))

(defun make-function-objective-function (function minimize-p)
  (if minimize-p
      (compile nil
               (lambda (ss)
                 (let* ((csp-view (make-csp-view-from-state ss))
                        (relaxation-cost (if (odo:annotation csp-view :relaxation)
                                             (odo:relaxation-cost (odo:annotation csp-view :relaxation))
                                             0)))
                   (+ (funcall function csp-view)
                      relaxation-cost))))
      (compile nil
               (lambda (ss)
                 (let* ((csp-view (make-csp-view-from-state ss))
                        (relaxation-cost (if (odo:annotation csp-view :relaxation)
                                             (odo:relaxation-cost (odo:annotation csp-view :relaxation))
                                             0))
                        (result (funcall function csp-view)))
                   (if (listp result)
                       (mapcar #'(lambda (x)
                                   (- (- x relaxation-cost)))
                               result)
                       (- (- result relaxation-cost))))))))

(defun make-attribute-objective-function (var-idx-map objective-fun minimize-p)
  (let* ((attributes-alist (copy-tree
                            (odo:attribute-values-alist
                             objective-fun)))
         (idx-alist (mapcar (lambda (x)
                              (let ((mapped-values (cdr x)))
                                (cons (gethash (car x) var-idx-map)
                                      (sort mapped-values
                                            (if minimize-p #'< #'>)
                                            :key #'cdr))))
                            attributes-alist)))
    (if minimize-p
        (compile
         nil
         (lambda (ss)
           (let* ((csp-view (make-csp-view-from-state ss))
                  (relaxation-cost (if (odo:annotation csp-view :relaxation)
                                       (odo:relaxation-cost (odo:annotation csp-view :relaxation))
                                       0)))
             (+ (reduce #'+ idx-alist
                        :key (lambda (x)
                               (let* ((var-idx (car x))
                                      (var (state-space/get-variable ss var-idx))
                                      (values-alist (cdr x)))
                                 (if (odo:assigned-p var)
                                     (assoc-value values-alist
                                                  (odo:assigned-value var)
                                                  :test #'=)
                                     (cdr (find-if (curry #'odo:in-domain-p var)
                                                   values-alist
                                                   :key #'car))))))
                relaxation-cost))))
        (compile
         nil
         (lambda (ss)
           (let* ((csp-view (make-csp-view-from-state ss))
                  (relaxation-cost (if (odo:annotation csp-view :relaxation)
                                       (odo:relaxation-cost (odo:annotation csp-view :relaxation))
                                       0)))
             (- (- (reduce #'+ idx-alist
                      :key (lambda (x)
                             (let* ((var-idx (car x))
                                    (var (state-space/get-variable ss var-idx))
                                    (values-alist (cdr x)))
                               (if (odo:assigned-p var)
                                   (assoc-value values-alist
                                                (odo:assigned-value var)
                                                :test #'=)
                                   (cdr (find-if (curry #'odo:in-domain-p var)
                                                 values-alist
                                                 :key #'car))))))
                   relaxation-cost))))))))

(defun make-compiled-objective-function (csp var-idx-map bounding-function)
  "Given a canonical CSP, return a function that is capable of also calculating
a bound."
  (let ((objective-fun (odo:objective-function csp))
        (objective-goal (odo:objective-goal csp)))
    (ecase objective-goal
      (:satisfy
       (setf bounding-function (constantly 0)
             objective-fun (constantly 0)))
      ((:maximize :minimize)
       (cond
         ((odo:expression-p objective-fun)
          (setf objective-fun
                (lambda (ss)
                  (let* ((csp-view (make-csp-view-from-state ss))
                         (relaxation-cost (if (odo:annotation csp-view :relaxation)
                                              (odo:relaxation-cost (odo:annotation csp-view :relaxation))
                                              0)))

                    (if (eql (odo:objective-goal csp) :minimize)
                        (+ (odo:eval-expression (odo:objective-function csp)
                                                :state-space csp-view)
                           relaxation-cost)
                        (- (+ (odo:eval-expression (odo:objective-function csp)
                                                   :state-space csp-view)
                              (- relaxation-cost))))))))
         ((functionp objective-fun)
          (setf objective-fun
                (make-function-objective-function objective-fun
                                                  (eql objective-goal
                                                       :minimize))))
         ((odo:attribute-objective-function-p objective-fun)
          (setf objective-fun
                (make-attribute-objective-function var-idx-map objective-fun
                                                   (eql objective-goal
                                                        :minimize))))
         ((eql objective-fun nil)
          (setf objective-fun
                (lambda (ss)
                  (let* ((csp-view (make-csp-view-from-state ss))
                         (relaxation-cost (if (odo:annotation csp-view :relaxation)
                                              (odo:relaxation-cost (odo:annotation csp-view :relaxation))
                                              0)))
                    relaxation-cost))))
         (t
          (error "Can't handle this objective function")))
       (unless bounding-function
         (setf bounding-function (odo:annotation csp :bounding-function)))
       (cond
         ((and (null bounding-function)
               (odo:expression-p (odo:objective-function csp)))
          (setf bounding-function
                (lambda (ss)
                  (let* ((csp-view (make-csp-view-from-state ss))
                         (relaxation-cost (if (odo:annotation csp-view :relaxation)
                                              (odo:relaxation-cost (odo:annotation csp-view :relaxation))
                                              0)))
                    (destructuring-bind (min-val max-val)
                        (odo:bounds (odo:objective-function csp)
                                    :state-space csp-view)
                      (ecase objective-goal
                        (:minimize
                         (+ min-val relaxation-cost))
                        (:maximize
                         (- (- max-val relaxation-cost)))))))))
         ((and (null bounding-function))
          (setf bounding-function objective-fun))

         ((functionp bounding-function)
          (setf bounding-function
                (make-function-objective-function bounding-function
                                                  (eql objective-goal
                                                       :minimize))))
         (t
          (error "Can't handle this objective function")))
       (compile nil
                (lambda (ss &optional bound-p)
                  (if bound-p
                      (funcall bounding-function ss)
                      (funcall objective-fun ss))))))))

(defun init-constraint-system-from-odo (csp
                                        bounding-function
                                        constraint-system-desc)
  "Given a CSP that follows the Odo API, return a state-space object."
  (let (canonical-csp
        state-space
        (var-idx-map (make-hash-table :test #'eq))
        (name-idx-map (make-hash-table :test #'equal))
        odo-var-list
        var-vector
        problem-spec)
    ;; First, canonicalize the CSP.
    (setf canonical-csp (canonicalize-csp csp constraint-system-desc))
    ;;(odo:write-csp-as-mzn canonical-csp "../home/lisp/common-lisp/enterprise/kirk-v2/test/csp_vars_simple.mzn")
    ;;(break "wrote out mzn")
    ;; Next, assign an index to every variable in the CSP.
    (setf odo-var-list (odo:state-space-list canonical-csp))
    (let ((i -1))
      (dolist (odo-var odo-var-list)
        (setf (gethash odo-var var-idx-map) (incf i))
        (setf (gethash (odo:name odo-var) name-idx-map) i)))
    ;; Then, make an array of variables for the new state space.
    (setf var-vector (make-array (length odo-var-list)
                                 :adjustable t :fill-pointer t))
    (setf var-vector (map-into var-vector
                               (lambda (x)
                                 (make-variable-from-odo-variable
                                  x (gethash x var-idx-map)))
                               odo-var-list))
    (setf problem-spec (make-problem-spec :orig-csp csp
                                          :canonical-orig-csp canonical-csp
                                          :var-map name-idx-map
                                          :constraint-system-desc
                                          constraint-system-desc))
    (setf state-space (make-copying-state-space
                       :meta (make-copying-state-space-meta
                              :annotations nil
                              :objective-goal
                              (odo:objective-goal canonical-csp)
                              :odo-objective-function
                              (odo:objective-function canonical-csp)
                              :compiled-objective-function
                              (make-compiled-objective-function
                               canonical-csp var-idx-map bounding-function)
                              :problem-spec problem-spec)
                       :var-vector var-vector
                       :new-data-head (problem-spec/new-data-tail
                                       problem-spec)))
    (setf (copying-state-space/constraint-system state-space)
          (build-constraint-system constraint-system-desc
                                   state-space
                                   canonical-csp
                                   var-idx-map))
    ;; Lastly, return the state space.
    state-space))
