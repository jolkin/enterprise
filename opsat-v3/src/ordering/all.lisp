(uiop:define-package #:opsat-v3/ordering/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/ordering/cdito/all
          #:opsat-v3/ordering/abstract-point
          #:opsat-v3/ordering/time-theory/all
          #:opsat-v3/ordering/state-theory/all)
  (:export :make-state-plan-ordering-solver
           :next-state-plan-ordering))

(in-package #:opsat-v3/ordering/all)

(setup-logger)

(defsection @opsat-v3-dev/ordering/all (:title "ordering state-plan"
                                        :export-children t)
  (@opsat-v3-dev/ordering/abstract-point section)
  (@opsat-v3-dev/ordering/time-theory/all section)
  (@opsat-v3-dev/ordering/cdito/all section)
  (@opsat-v3-dev/ordering/state-theory/all section)

  (make-state-plan-ordering-solver function)
  (init-clauses function)
  (next-state-plan-ordering function))


(defun make-state-plan-ordering-solver (state-plan)
  (let ((stn (init-stn state-plan)))
    (when (stn-consistent? stn)
      (let* ((apa (init-abstract-point-array state-plan stn))
             (n (length apa))
             (symbols (loop :for i :to (1- n) :collect i))
             (order (make-array n :initial-contents symbols))
             (time-theory (make-time-theory order stn apa))
             (state-theory (make-state-theory order state-plan apa)))
        (make-ordering-problem
         :symbols (loop :for i :to (1- n) :collect i)
         :order order
         :clauses (init-clauses apa)
         :i 0 :j 0
         :theories (list time-theory state-theory))))))

(defun init-clauses (apa)
  (let ((table (event-idx-table apa))
        clauses)
    (loop
       :for ap :across apa
       :for idx-b := 0 :then (1+ idx-b)
       :for precedence-events := (ap-precedent-events ap)
       :do
       (loop
          :for a :in precedence-events
          :for idx-a := (gethash a table)
          :do (push (list (cons idx-a idx-b)) clauses))
       :finally (return clauses))))

(defun next-state-plan-ordering (state-plan-ordering-problem)
  ;; (format t "~%Search Next STATE-PLAN Solution ~%")
  (when state-plan-ordering-problem
    (next-order state-plan-ordering-problem)))
