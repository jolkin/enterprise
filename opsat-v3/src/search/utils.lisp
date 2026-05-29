(uiop:define-package #:opsat-v3/search/utils
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/search/defs
          #:opsat-v3/state-space/defs
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/constraint-system/simple-propagation
          #:opsat-v3/odo/variables
          #:alexandria)
  (:import-from #:odo))

(in-package #:opsat-v3/search/utils)

(setup-logger)

(defsection @opsat-v3-dev/search/utils (:title "searcher utilities")
  "This section describes some utility functions for searchers."
  (all-discrete-assigned function)
  (output-variables-assigned-p function)
  (eval-lb function)
  (eval-objective function)
  (bound-<-p function))

(defun all-discrete-assigned (ss)
  (loop
     :for var-idx :below (state-space/number-of-variables ss)
     :for var := (state-space/get-variable ss var-idx)
     :always (or (and
                  (not (odo:boolean-domain-p var))
                  (not (odo:integer-domain-p var)))
                 (odo:assigned-p var))))

(defun output-variables-assigned-p (searcher ss)
  (if (searcher/output-variables-provided searcher)
      (let ((result t))
        (dotimes (i (length (searcher/output-variable-flags searcher)) result)
          (setf result (and result
                            (or (zerop (aref (searcher/output-variable-flags searcher) i))
                                (odo:assigned-p (state-space/get-variable ss i))
                                (not (odo:discrete-domain-p (state-space/get-variable ss i))))))
          (unless result
            (return nil))))
      (all-discrete-assigned ss)))

(defun eval-lb (state-space)
  (let ((objective (state-space/compiled-objective-function state-space)))
    (funcall objective state-space t)))

(defun eval-objective (state-space)
  (let ((objective (state-space/compiled-objective-function state-space)))
    (funcall objective state-space nil)))

(defun bound-<-p (bound-1 bound-2)
  (or (null bound-2)
      (if (listp bound-1)
          (uiop:lexicographic< #'< bound-1 bound-2)
          (< bound-1 bound-2))))
