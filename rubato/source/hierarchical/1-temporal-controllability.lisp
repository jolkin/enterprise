(in-package #:rubato/hierarchical)

(defun make-policy (stnu)
  (check-type stnu temporal-network)
  t)

(defun run-level-1-subroutine (stnu &key (policy-type :static))
  (multiple-value-bind (controllablep negcycle)
      (call-stnu-checker stnu
                         :controllability (ecase policy-type
                                            (:static :strong)
                                            (:dynamic :dynamic)))
    (if (not controllablep)
        (values nil nil negcycle)
        (values t (make-policy stnu) nil))))
