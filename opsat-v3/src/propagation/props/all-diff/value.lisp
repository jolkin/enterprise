(uiop:define-package #:opsat-v3/propagation/props/all-diff/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:shadow #:median)
  (:import-from #:odo))

(in-package #:opsat-v3/propagation/props/all-diff/value)

(defsection @opsat-v3-dev/propagation/props/all-diff/value (:title "All-diff value propagator")
  (make-all-diff-value-propagator function)
  (all-diff-value-propagate! function))

(define-propagator all-diff-value
  (vars nil :type :variable-vector))

(define-propagation-method (all-diff-value) ()
  (all-diff-value-propagate! -vars-)
  (if (<= (xlength -vars-) 1)
      :subsumed
      :fixed-point))

(defun all-diff-value-propagate! (vars)
  (iter (for rem-var := (xfind-if (lambda (v)
                                    (and (odo:assigned-p v)
                                         (eql (odo:variable-activation-status v)
                                              :active)))
                                  vars))
        (while rem-var)
        (for rem-val := (odo:assigned-value rem-var))
        (xdelete rem-var vars)
        (iter (for v :in-opsat-v3-xvector vars)
              (assert! v :/= rem-val)))
  (let ((d nil)
        (num-active-vars 0))
    (iter (for v :in-opsat-v3-xvector vars)
          (when (eql (var-base/active-p v) t)
            (incf num-active-vars)
            (for it := (odo:range-iterator v))
            (iter (until (odo:it-done it))
                  (for (values lb ub) := (odo:it-next it))
                  (unionf d (iota (1+ (- ub lb)) :start lb)))))
    (when (< (length d) num-active-vars)
      (fail))))

(defun make-all-diff-value-propagator (vars)
  (make-all-diff-value :vars vars))

(define-propagator-subscriber ((p all-diff-value))
  (iter (for var :in-opsat-v3-xvector -vars-)
        (subscribe! -constraint-system- var p :value)))

(defmethod propagator/describe ((p all-diff-value))
  (let* ((var-list (map 'list (lambda (x) (list :var x)) (%all-diff-value/vars p)))
         (arg-list (butlast (mapcan (lambda (x) (list x ", ")) var-list))))
    `("all-diff(" ,@arg-list ")")))
