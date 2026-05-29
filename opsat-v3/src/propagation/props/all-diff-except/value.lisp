(uiop:define-package #:opsat-v3/propagation/props/all-diff-except/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:import-from #:odo))

(in-package #:opsat-v3/propagation/props/all-diff-except/value)

(defsection @opsat-v3-dev/propagation/props/all-diff-except/value (:title "all-diff-except value propagator")
  (make-all-diff-except-value-propagator function)
  (all-diff-except-value-propagate! function))

(define-propagator all-diff-except-value
  (vars nil :type :variable-vector)
  (value nil :type :int
         :read-only t))

(define-propagation-method (all-diff-except-value) ()
  (all-diff-except-value-propagate! -vars- -value-)
  (if (<= (xlength -vars-) 1)
      :subsumed
      :fixed-point))

(defun all-diff-except-value-propagate! (vars value)
  (iter (for rem-var := (xfind-if (lambda (v)
                                    (and (odo:assigned-p v)
                                         (eql (var-base/active-p v) t)))
                                  vars))
        (while rem-var)
        (for rem-val := (odo:assigned-value rem-var))
        (xdelete rem-var vars)
        (unless (= rem-val value)
          (iter (for v :in-opsat-v3-xvector vars)
                (assert! v :/= rem-val))))
  (let ((d nil)
        (num-relevant-vars 0))
    (iter (for v :in-opsat-v3-xvector vars)
          (when (and (eql (var-base/active-p v) t)
                     (not (odo:in-domain-p v value)))
            (incf num-relevant-vars)
            (for it := (odo:range-iterator v))
            (iter (until (odo:it-done it))
                  (for (values lb ub) := (odo:it-next it))
                  (unionf d (iota (1+ (- ub lb)) :start lb)))))
    (when (< (length d) num-relevant-vars)
      (fail))))

(defun make-all-diff-except-value-propagator (vars value)
  (make-all-diff-except-value :vars vars
                              :value value))

(define-propagator-subscriber ((p all-diff-except-value))
  (iter (for var :in-opsat-v3-xvector -vars-)
        (subscribe! -constraint-system- var p :value)))

(defmethod propagator/describe ((p all-diff-except-value))
  (let* ((var-list (map 'list (lambda (x) (list :var x)) (%all-diff-except-value/vars p)))
         (arg-list (butlast (mapcan (lambda (x) (list x ", ")) var-list))))
    `("all-diff-except(" ,(princ-to-string (%all-diff-except-value/value p)) ", "
                         ,@arg-list ")")))
