(uiop:define-package #:opsat-v3/test/ordering/jss
    (:use #:cl
          #:anaphora
          #:fiveam
          #:opsat-v3/test/defs
          #:opsat-v3/ordering/all
          #:opsat-v3/ordering/cdito/all
          #:opsat-v3/ordering/cdito/theory)
  (:import-from :odo))

(in-package #:opsat-v3/test/ordering/jss)

(def-suite :opsat-v3/ordering/jss :in :opsat-v3)
(in-suite :opsat-v3/ordering/jss)


(defun jss ()
  (format nil "\n start testing A Simple Job Shop Scheduling Problem")

  (let* ((start-event (odo:make-event :value 0 :name 'start))
         (state-plan (odo:make-state-plan :name :simple-jss :start-event start-event))
         (job1-start (odo:make-event :name 'job1-start))
         (job1-end (odo:make-event :name 'job1-end))
         (job2-start (odo:make-event :name 'job2-start))
         (job2-end (odo:make-event :name 'job2-end))
         (job1-machine (odo:make-state-variable '((member "m1" "m2")) :name 'job1-machine))
         (job2-machine (odo:make-state-variable '((member "m1" "m2")) :name 'job2-machine))

         (job1 (odo:make-episode :start-event job1-start
                                 :end-event job1-end
                                 :temporal-constraint (odo:simple-temporal job1-start job1-end :lower-bound 1 :upper-bound 2)
                                 :over-all-constraints (list (odo:make-state-constraint
                                                              (odo:not (odo:equal
                                                                        (odo:@ job1-machine odo:+current-time+)
                                                                        (odo:@ job2-machine odo:+current-time+)))))
                                 :name 'job1))

         (job2 (odo:make-episode :start-event job2-start
                                 :end-event job2-end
                                 :temporal-constraint (odo:simple-temporal job2-start job2-end :lower-bound 1 :upper-bound 2)
                                 :over-all-constraints (list (odo:make-state-constraint
                                                              (odo:not (odo:equal
                                                                        (odo:@ job1-machine odo:+current-time+)
                                                                        (odo:@ job2-machine odo:+current-time+)))))
                                 :name 'job2))

         (tc1 (odo:make-constraint (odo:simple-temporal job2-end
                                                        job1-start
                                                        :upper-bound 2)
                                   :name 'overall-time-bound)))


    ;; Add the other variables
    (odo:state-space-add! state-plan job1-machine)
    (odo:state-space-add! state-plan job2-machine)
    (odo:add-goal-episode! state-plan job1 job2)
    (odo:add-constraint! state-plan tc1)

    (format t "\n State Plan ~A" state-plan)

    (next-state-plan-ordering (make-state-plan-ordering-solver state-plan))
    t))


(test jss (jss))
