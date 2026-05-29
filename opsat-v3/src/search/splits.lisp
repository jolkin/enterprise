(uiop:define-package #:opsat-v3/search/splits
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/search/defs
          #:opsat-v3/state-space/defs
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/constraint-system/simple-propagation-impl
          #:opsat-v3/constraint-system/defs
          #:opsat-v3/propagation/props/defs
          #:opsat-v3/odo/csp-view
          #:opsat-v3/odo/variables
          #:alexandria)
  (:import-from #:odo))

(in-package #:opsat-v3/search/splits)

(setup-logger)

(defsection @opsat-v3-dev/search/splits (:title "searcher utilities")
  "This section describes some utility functions for searchers."
  (auto-split-state function))

(defun find-variable-to-split-on (searcher ss)
  (flet ((key-function (var)
           (list (if (or (odo:annotation var :cs/introduced/reif)
                         (odo:annotation var :cs/introduced))
                     most-positive-fixnum
                     (if (odo:annotation var :priority)
                         (progn
                           ;;(break "hit prio")
                           (odo:annotation var :priority))
                         (1- most-positive-fixnum)))
                 (odo:size var))))
    (declare (dynamic-extent (function key-function)))
    (loop
       :with result := nil
       :with min-so-far := (list most-positive-fixnum most-positive-fixnum)
       :for var-idx :below (state-space/number-of-variables ss)
       :for var := (state-space/get-variable ss var-idx)
       :when (and (not (odo:assigned-p var))
                  (or (odo:integer-domain-p var)
                      (odo:boolean-domain-p var))
                  (or (not (searcher/output-variables-provided searcher))
                      (and
                       (< (var-base/index var) (length (searcher/output-variable-flags searcher)))
                       (plusp (bit (searcher/output-variable-flags searcher) (var-base/index var))))))
       :do
         (let ((key-val (key-function var)))
           (when (uiop:lexicographic< #'< key-val min-so-far)
             (setf min-so-far key-val)
             (setf result var)))
       :finally (return result))))

(defun reset-state-space-relaxation (ss)
  (let ((annotations (state-space/annotations ss)))
    (when (getf annotations :relaxation)
      (setf (getf annotations :relaxation) nil))
    (setf (state-space/annotations ss) annotations)))

(defun split-state-on-var (ss var assertions)
  (let ((num-new-states (length assertions))
        (out nil))
    (dotimes (i (1- num-new-states))
      (push (copy-state-space ss) out))
    (incf (copying-simple-cs/generation (state-space/constraint-system ss)))
    (push ss out)
    (mapc (lambda (x y)
            ;; Reset relaxation for copied state space
            (reset-state-space-relaxation x)
            (apply #'assert!
                   (state-space/get-variable x (var-base/index var))
                   y))
          out assertions)
    out))

(defun split-state (ss assertions)
  (let ((num-new-states (length assertions))
        (out nil))
    (dotimes (i (1- num-new-states))
      (push (copy-state-space ss) out))
    (incf (copying-simple-cs/generation (state-space/constraint-system ss)))
    (push ss out)
    (mapc (lambda (x y)
            ;; Reset relaxation for copied state space
            (reset-state-space-relaxation x)
            (mapc (lambda (z)
                    (apply #'assert!
                           (state-space/get-variable x (var-base/index (first z)))
                           (rest z)))
                  y))
          out assertions)
    out))

(defun split-min-assertions (var)
  (if (eql (var-base/active-p var) :unknown)
      ;; Split on its activation status instead of values.
      (list `(:active t)
            `(:active nil))
      ;; Split on its values
      (cond
        ((odo:integer-domain-p var t)
         (let ((min-value (odo:min-val var)))
           (list `(:= ,min-value)
                 `(:> ,min-value))))
        ((odo:boolean-domain-p var t)
         (list `(:= nil)
               `(:= t)))
        (t
         (error "Don't know how to SPLIT-MIN this var.")))))

(defun split-value (ss var)
  (let ((user-fun (odo:annotation var :split-rule)))
    (cond
      ((and user-fun
            (odo:annotation var :odo-transform/enum-map nil))
       (let* ((wrapped-var (make-enum-wrapper :var var))
              (assertions (funcall user-fun wrapped-var)))
         (split-state-on-var ss var
                             (mapcar (lambda (x)
                                       (list* (first x)
                                              (mapcar (curry #'enum-wrapper-map-to-integer wrapped-var)
                                                      (rest x))))
                                     assertions))))
      (user-fun
       (split-state-on-var ss var (funcall user-fun var)))
      (t
       (split-state-on-var ss var (split-min-assertions var))))))

(defun find-min (list &key (key #'identity))
  (loop
     :with min-val := most-positive-fixnum
     :with min-obj := nil
     :for obj :in list
     :for val := (funcall key obj)
     :when (< val min-val)
     :do (setf min-val val
               min-obj obj)
     :finally (return (values min-obj min-val))))

(defun split-with-user-function (searcher ss csp)
  ;; TODO: THIS WILL NOT WORK WITH ENUMERATED-VARIABLES.
  (let ((assertions (funcall (odo:annotation csp :opsat/split-function) csp)))
    (if assertions
        (split-state ss assertions)
        (auto-split-state-1 searcher ss))))

(defun auto-split-state-1 (searcher ss)
  ;; Determine if any propagators provide split advice.
  (if (searcher/split-on-constraints-p searcher)
      (let* ((cs (state-space/constraint-system ss))
             (propagators (remove-if-not #'propagator/can-split-p
                                         (constraint-system/propagator-list cs))))
        (if propagators
            ;; Find the propagator that will result in the fewest children.
            (let* ((p (find-min propagators :key (rcurry #'propagator/split-count cs ss)))
                   (assertions (propagator/split-advice p cs ss)))
              (split-state ss assertions))
            (auto-split-state-on-variable searcher ss)))
      (auto-split-state-on-variable searcher ss)))

(defun auto-split-state (searcher ss)
  ;; Determine if the user has provided a split function
  (let* ((csp-view (make-csp-view-from-state ss))
         (split-f (odo:annotation csp-view :opsat/split-function)))
    (if split-f
        (split-with-user-function searcher ss csp-view)
        (auto-split-state-1 searcher ss))))

(defun auto-split-state-on-variable (searcher ss)
  (let* ((variable (find-variable-to-split-on searcher ss)))
    (nreverse (split-value ss variable))))
