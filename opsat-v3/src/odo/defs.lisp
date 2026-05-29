(uiop:define-package #:opsat-v3/odo/defs
    (:use #:cl
          #:opsat-v3/doc)
  (:import-from #:odo))

(in-package #:opsat-v3/odo/defs)

(defsection @opsat-v3-dev/odo/defs ()
  (make-propagator function)
  (%make-propagator generic-function))

(defun make-propagator (constraint-or-variable &optional negated-p)
  (when constraint-or-variable
    (if (or (odo:variable-p constraint-or-variable)
            (odo:conditional-variable-p constraint-or-variable))
        (%make-propagator :variable constraint-or-variable negated-p)
        (let ((pred (if (odo:expression-p constraint-or-variable)
                        constraint-or-variable
                        (odo:expression constraint-or-variable))))
          (if (or (odo:variable-p pred)
                  (odo:conditional-variable-p pred))
              (%make-propagator :variable pred negated-p)
              (%make-propagator (odo:operator pred) pred negated-p))))))

(defgeneric %make-propagator (type pred &optional negated-p))
