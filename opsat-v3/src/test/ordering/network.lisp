(uiop:define-package #:opsat-v3/test/ordering/network
    (:use #:cl
          #:anaphora
          #:fiveam
          #:opsat-v3/test/defs
          #:opsat-v3/ordering/all
          #:opsat-v3/ordering/cdito/all
          #:opsat-v3/ordering/cdito/theory)
  (:import-from :odo))

(in-package #:opsat-v3/test/ordering/network)

(def-suite :opsat-v3/ordering/network :in :opsat-v3)
(in-suite :opsat-v3/ordering/network)


(defun network (mission-bound)
  (format nil "\n start testing A Network Problem")

  (let* ((e0 (odo:make-event :value 0 :name 'e0))
         (e1 (odo:make-event :name 'e1))
         (e2 (odo:make-event :name 'e2))
         (e3 (odo:make-event :name 'e3))
         (e4 (odo:make-event :name 'e4))
         (e5 (odo:make-event :name 'e5))
         (e6 (odo:make-event :name 'e6))
         (state-plan (odo:make-state-plan :name :simple-jss :start-event e0))

         (choose-flowA (odo:make-state-variable '((member 0 1))))
         (choose-flowB (odo:make-state-variable '((member 0 1))))
         (choose-flowC (odo:make-state-variable '((member 0 1))))

         (flowA (odo:make-episode :start-event e1
                                  :end-event e5
                                  :over-all-constraints (list (odo:make-state-constraint
                                                               (odo:equal
                                                                (odo:@ choose-flowA odo:+current-time+)
                                                                1)))
                                  :name 'flowA))

         (flowB (odo:make-episode :start-event e2
                                  :end-event e3
                                  :over-all-constraints (list (odo:make-state-constraint
                                                               (odo:equal
                                                                (odo:@ choose-flowB odo:+current-time+)
                                                                1)))
                                  :name 'flowB))

         (flowC (odo:make-episode :start-event e2
                                  :end-event e4
                                  :over-all-constraints (list (odo:make-state-constraint
                                                               (odo:equal
                                                                (odo:@ choose-flowC odo:+current-time+)
                                                                1)))
                                  :name 'flowC))
         (overall (odo:make-episode :start-event e0
                                    :end-event e6
                                    :over-all-constraints (list (odo:make-state-constraint
                                                                 (odo:not
                                                                  (odo:and
                                                                   (odo:equal (odo:@ choose-flowA odo:+current-time+) 1)
                                                                   (odo:equal (odo:@ choose-flowB odo:+current-time+) 1)
                                                                   (odo:equal (odo:@ choose-flowC odo:+current-time+) 1)))))
                                    :name 'overall))

         (dflowA (odo:make-constraint (odo:simple-temporal e1 e5 :lower-bound 30 :upper-bound 60) :name 'dflowA))
         (dflowB (odo:make-constraint (odo:simple-temporal e2 e3 :lower-bound 30 :upper-bound 60) :name 'dflowB))
         (dflowC (odo:make-constraint (odo:simple-temporal e2 e4 :lower-bound 30 :upper-bound 60) :name 'dflowC))
         (doverall (odo:make-constraint (odo:simple-temporal e0 e6 :lower-bound 0 :upper-bound mission-bound) :name 'doverall))
         (tc11 (odo:make-constraint (odo:simple-temporal e1 e6 :lower-bound 0.1) :name 'tc11))
         (tc21 (odo:make-constraint (odo:simple-temporal e2 e6 :lower-bound 0.1) :name 'tc21))
         (tc31 (odo:make-constraint (odo:simple-temporal e3 e6 :lower-bound 0.1) :name 'tc31))
         (tc41 (odo:make-constraint (odo:simple-temporal e4 e6 :lower-bound 0.1) :name 'tc41))
         (tc51 (odo:make-constraint (odo:simple-temporal e5 e6 :lower-bound 0.1) :name 'tc51))
         (tc12 (odo:make-constraint (odo:simple-temporal e0 e1 :lower-bound 0.1) :name 'tc12))
         (tc22 (odo:make-constraint (odo:simple-temporal e0 e2 :lower-bound 0.1) :name 'tc22))
         (tc32 (odo:make-constraint (odo:simple-temporal e0 e3 :lower-bound 0.1) :name 'tc32))
         (tc42 (odo:make-constraint (odo:simple-temporal e0 e4 :lower-bound 0.1) :name 'tc42))
         (tc52 (odo:make-constraint (odo:simple-temporal e0 e5 :lower-bound 0.1) :name 'tc52)))


    ;; Add the other variables
    (odo:state-space-add! state-plan choose-flowA)
    (odo:state-space-add! state-plan choose-flowB)
    (odo:state-space-add! state-plan choose-flowC)
    (odo:state-space-add! state-plan e1)
    (odo:state-space-add! state-plan e2)
    (odo:state-space-add! state-plan e3)
    (odo:state-space-add! state-plan e4)
    (odo:state-space-add! state-plan e5)
    (odo:state-space-add! state-plan e6)
    (odo:add-goal-episode! state-plan flowA flowB flowC overall)
    (odo:add-constraint! state-plan dflowA)
    (odo:add-constraint! state-plan dflowB)
    (odo:add-constraint! state-plan dflowC)
    (odo:add-constraint! state-plan doverall)
    (odo:add-constraint! state-plan tc11)
    (odo:add-constraint! state-plan tc21)
    (odo:add-constraint! state-plan tc31)
    (odo:add-constraint! state-plan tc41)
    (odo:add-constraint! state-plan tc51)
    (odo:add-constraint! state-plan tc12)
    (odo:add-constraint! state-plan tc22)
    (odo:add-constraint! state-plan tc32)
    (odo:add-constraint! state-plan tc42)
    (odo:add-constraint! state-plan tc52)

    ;; (format t "\n State Plan ~A" state-plan)

    (not (null (next-state-plan-ordering (make-state-plan-ordering-solver state-plan))))))


(test network1 (is (equalp t (network 61))))
(test network2 (is (equalp nil (network 59))))
