(uiop:define-package #:opsat-v3/state-space/defs
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/propagation/props/defs
          #:opsat-v3/conditions
          #:opsat-v3/odo/problem-spec))

(in-package #:opsat-v3/state-space/defs)

(defsection @opsat-v3-dev/state-space/defs
    (:title "State Space Base Functionality")
  "This section describes the basic state space functionality provided by opsat."

  (propagate! generic-function)
  (copy-state-space generic-function)
  (state-space/get-variable generic-function)
  (state-space/objective-goal generic-function)
  (state-space/odo-objective-function generic-function)
  (state-space/compiled-objective-function generic-function)
  (state-space/number-of-variables generic-function)
  (state-space/problem-spec generic-function)
  (state-space/annotations generic-function)
  (state-space/dirty-p generic-function)
  (state-space/mark-as-dirty! generic-function)
  (state-space/mark-as-clean! generic-function)
  (state-space/need-propagation-p generic-function)
  (state-space/mark-as-need-propagation! generic-function)
  (state-space/mark-as-propagated! generic-function)
  (state-space/wipeout-p generic-function)
  (state-space/mark-wipeout! generic-function)
  (state-space/new-data-head generic-function)
  (%state-space/process-new-data! generic-function)
  (state-space/process-new-data! function)
  (state-space/constraint-system generic-function))

(defgeneric propagate! (state-space))

(defgeneric state-space/get-variable (ss var-idx))

(defgeneric state-space/objective-goal (ss))

(defgeneric state-space/odo-objective-function (ss)
  (:documentation "The odo objective function for this state space."))

(defgeneric state-space/compiled-objective-function (ss)
  (:documentation "A function that evaluates the objective and a bound on the
objective. Has the lambda list (state-space &optional boundp). This function
takes the goal (min/max) into account and makes everything in terms of
minimizing cost."))

(defgeneric state-space/number-of-variables (ss))

(defgeneric state-space/problem-spec (ss))

(defgeneric state-space/annotations (ss))

(defgeneric (setf state-space/annotations) (new-value ss))

(defgeneric state-space/dirty-p (ss))

(defgeneric state-space/mark-as-dirty! (ss))

(defgeneric state-space/mark-as-clean! (ss))

(defgeneric state-space/need-propagation-p (ss))

(defgeneric state-space/mark-as-need-propagation! (ss))

(defgeneric state-space/mark-as-propagated! (ss))

(defgeneric state-space/wipeout-p (ss))

(defgeneric state-space/mark-wipeout! (ss))

(defgeneric state-space/new-data-head (ss))

(defgeneric state-space/constraint-system (ss))

(defgeneric (setf state-space/new-data-head) (new-value ss))

(defgeneric %state-space/process-new-data! (data ss))

(defun state-space/process-new-data! (ss)
  (when (first (state-space/new-data-head ss))
    (handler-case
        (loop :with data
           :until (null (first (state-space/new-data-head ss)))
           :do
           (setf data (pop (state-space/new-data-head ss)))
           (%state-space/process-new-data! data ss))
      (domain-wipeout ()
        (state-space/mark-wipeout! ss))
      (propagation-failure ()
        (state-space/mark-wipeout! ss)))
    (state-space/mark-as-need-propagation! ss)
    t))
