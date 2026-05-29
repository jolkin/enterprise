(uiop:define-package #:kirk-v2-tests/benchmark-random-tpns
    (:use #:cl
          #:fiveam
          #:kirk-v2
          #:mtk-executive
          #:magellan-executive
          #:anaphora)
  )

(in-package #:kirk-v2-tests/benchmark-random-tpns)

(fiveam:def-suite :kirk-v2-tests/benchmark-random-tpns :in :kirk-v2)

(fiveam:in-suite :kirk-v2-tests/benchmark-random-tpns)

;; NOTE this whole functionality needs to be redone when I better figure out
;; when it makes the most sense to add ALL variables to the state plan
;; doing it ad hoc feels bad
(defun grounded-to-state-spaces-mag (args state-plan)
  (mapcar (lambda (x)
            (state-space-class-conversion-mag state-plan x)) args))

;; NOTE DOCS: this function converts a grounded RMPL argument (specifically a class) to an odo state space
(defun state-space-class-conversion-mag (state-plan arg)
  (let* ((state-variable-list (mapcar (lambda (x)
                                       (c2mop:slot-value-using-class
                                        (class-of arg) arg x))
                                      (c2mop:class-slots (class-of arg))))
         (new-state-space (odo:make-state-space)))
    (dolist (var state-variable-list)
      (if (not (odo:state-space-get state-plan (odo:state-variable-name var) nil NIL))
      (odo:state-space-add! state-plan var)))
    state-variable-list))
    ;;(dolist (var state-variable-list)
    ;;  (odo:state-space-add! new-state-space var))
   ;; new-state-space))

(defun has-match (const const-list)
  (dolist (c const-list)
    (when (expr-eq (odo:expression const) (odo:expression c))
      (format t "Match: ~S <--> ~S~%" (odo:name const) (odo:name c))
      (return-from has-match t))))

(defun expr-eq (expr-1 expr-2)
  (let* ((op1 (odo:operator expr-1))
         (op2 (odo:operator expr-2)))
    (if (eql op1 op2)
        (case op1
          (odo:->
              (expr-eq (odo:application-argument-value expr-1 'odo:right)
                       (odo:application-argument-value expr-2 'odo:right)))
          (odo:simple-temporal
           (let ((from-1 (odo:application-argument-value expr-1 'odo:from))
                 (to-1 (odo:application-argument-value expr-1 'odo:to))
                 (lb-1 (odo:application-argument-value expr-1 'odo:lower-bound))
                 (ub-1 (odo:application-argument-value expr-1 'odo:upper-bound))
                 (from-2 (odo:application-argument-value expr-2 'odo:from))
                 (to-2 (odo:application-argument-value expr-2 'odo:to))
                 (lb-2 (odo:application-argument-value expr-2 'odo:lower-bound))
                 (ub-2 (odo:application-argument-value expr-2 'odo:upper-bound)))
             (and (string= (odo:name from-1) (odo:name from-2))
                  (string= (odo:name to-1) (odo:name to-2))
                  (eql lb-1 lb-2)
                  (eql ub-1 ub-2))))
          (otherwise (break "non termporal")))
        nil)))

(defun ht-to-list (ht)
  (loop for key being the hash-keys of ht collect (gethash key ht)))


(fiveam:def-test test-pipeline ()
  (with-open-file (out (asdf:system-relative-pathname :kirk-v2
                        "test/benchmark-records-resources-v2.txt")
                       :direction :output
                       :if-exists :supersede
                       :if-does-not-exist :create)
    (format out "test-num,size,checker-calls~%")
    (dotimes (ic 50)
      (let* ((rmpl:*environment* (rmpl:make-environment))
             (benchmark-records ())
             (i (+ ic 0))
             (target-file (format nil "examples/bench/prob-~D/control_program.rmpl" i)))

        (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 target-file))
        (let* (
               (child-executive (make-instance 'mtk-executive:echo-executive))
               ;;(child-executive (make-instance 'subprocess-executive :command #'log-event-execution))
               ;;(p (print (rmpl/package:find-package :glider)))
               ;;(magellan (make-instance 'magellan-executive::magellan-executive))
               (kirk (make-instance 'kirk-v2:kirk-executive
                                    :child-executive child-executive
                                    ;;:clock clock
                                    :tolerance 5
                                    :dynamic-p t
                                    ;;:verbose t
                                    :simulate-p t))

               (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                         :env rmpl:*environment*
                                         :initial-state (find-symbol (string :start-state)
                                                                     (rmpl/package:find-package :cogrob))))


               (init-ht (rmpl/initial-states::initial-state-objects-ht
                         (rmpl:get-initial-state (mtk-executive::initial-state-of kirk-init))))
               (empty-print (print init-ht))

               ;;(empty (break "pre-glider"))
               ;;(glider-1 (gethash 'glider-1 init-ht));;'simple-auv-magellan::glider init-ht))
               ;;(glider-2 (gethash 'glider-2 init-ht))
               (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                         :env rmpl:*environment*
                                         :function-args (ht-to-list init-ht)
                                         :function-designator (find-symbol (string :main)
                                                                           (rmpl/package:find-package :cogrob))))
               (kirk-model (make-instance 'mtk-executive::rmpl-model
                                          :env rmpl:*environment*
                                          :model (find-symbol (string :test-model)
                                                              (rmpl/package:find-package :cogrob))))


               (kirk-context (mtk-executive:make-execution-context
                              kirk kirk-model kirk-goal kirk-init ()))
               (goal-func (mtk-executive:goal-function-of kirk-goal))
               (goal-func-args (mtk-executive:goal-function-args-of kirk-goal))
               (automaton (rmpl/control-programs::control-program-automaton goal-func goal-func-args))
               (kirk-full-plan (rmpl/state-plan/state-plan::automaton-to-state-plan automaton :horizon 25))
               ;;(kirk-expanded-plan (rmpl/state-plan/state-plan::automaton-to-state-plan automaton :horizon 10))

               (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
               ;;(expanded-csp (kirk-v2/planner::state-plan-to-csp kirk-planner kirk-expanded-plan))
               ;;(full-csp (kirk-v2/planner::state-plan-to-csp kirk-planner kirk-full-plan))
               ;;(prin-lin (format t "~S" full-csp))
               (match-count 0)

               (start-time (get-internal-real-time))
               (output (mtk-executive:simple-executive-planner-next-plans kirk-planner))
               (con-calls (nth 1 output))
               )
          ;;(kirk-v2/planner::expand-state-plan kirk-expanded-plan expanded-csp kirk-planner)
          ;;(dolist (exp-c (odo:constraint-list kirk-expanded-plan))
          ;;  (incf match-count)
          ;;  (if (has-match exp-c (odo:constraint-list kirk-full-plan))
          ;;      (format t "Match #: ~D~%" match-count)
           ;;     (break "found mismatch: ~S~%" (odo:name exp-c))))
          ;;(break "compare plans")
          ;;(format out "~D,~D~%" i (length (odo::goal-episode-list kirk-full-plan))))))))

          (format out "~D,~D,~D~%" i (float (/ (- (get-internal-real-time) start-time) internal-time-units-per-second))
                  con-calls
                  ))))))
