(in-package :magellan-executive/test)

(defun make-exogenous-state-plan (start-event glider-1 glider-2)
  (let ((exo-start-event (odo:make-event :value -1 :name "exo-start")))
    (anaphora:aprog1 (odo:make-state-plan :name "exogenous"
                             :state-event exo-start-event)
      (let* ((initial-episode (odo:make-episode :name "initial-conditions"
                                            :start-event exo-start-event
                                            :end-event start-event
                                            :end-constraints
                                            (list (odo:make-state-constraint
                                                   (odo:odo-equal glider-1 (list 10 0)))
                                                  (odo:make-state-constraint
                                                   (odo:odo-equal glider-2 (list 0 10)))))))
        (odo:state-space-add! it start-event)
        (odo:add-goal-episode! it initial-episode)))))


(defun make-goal-state-plan (start-event glider-1 glider-2 g1-velocity g2-velocity)
  (anaphora:aprog1 (odo:make-state-plan :name "goal"
                               :start-event start-event)
    (let* ((end-event (odo:make-event :name "end-event"))
           (sample-c-start (odo:make-event :name "sample-c-start"))
           (sample-d-start (odo:make-event :name "sample-d-start"))
           (sample-c-end (odo:make-event :name "sample-c-end"))
           (sample-d-end (odo:make-event :name "sample-d-end"))
           (rendezvous-end (odo:make-event :name "rendezvous-end"))
           (communicate-end (odo:make-event :name "communicate-end"))

           (sample-c (odo:make-episode :name "sample-c"
                                       :start-event sample-c-start
                                       :end-event sample-c-end
                                       :temporal-constraint (odo:make-constraint
                                                             (odo:simple-temporal sample-c-start
                                                                                 sample-c-end
                                                                                 :lower-bound 5
                                                                                 :upper-bound 10))
                                       :over-all-constraints
                                       (list (odo:make-state-constraint
                                              (odo:geom-within glider-1 "region C")))))
           (sample-d (odo:make-episode :name "sample-d"
                                       :start-event sample-d-start
                                       :end-event sample-d-end
                                       :temporal-constraint (odo:make-constraint
                                                             (odo:simple-temporal sample-d-start
                                                                                 sample-d-end
                                                                                 :lower-bound 5
                                                                                 :upper-bound 10))
                                       :over-all-constraints
                                       (list (odo:make-state-constraint
                                              (odo:geom-within glider-2 "region D")))))
           (rendezvous-g1 (odo:make-episode :name "rendezvous-g1"
                                            :start-event sample-c-end
                                            :end-event rendezvous-end
                                            :temporal-constraint (odo:make-constraint
                                                                  (odo:simple-temporal sample-c-end
                                                                                 rendezvous-end
                                                                                 :lower-bound 0.01
                                                                                 :upper-bound 20))
                                            :end-constraints
                                            (list (odo:make-state-constraint
                                                   (odo:agent-separation glider-1 glider-2 :max 10.0)))))
           (rendezvous-g2 (odo:make-episode :name "rendezvous-g2"
                                            :start-event sample-d-end
                                            :end-event rendezvous-end
                                            :temporal-constraint (odo:make-constraint
                                                                  (odo:simple-temporal sample-d-end
                                                                                 rendezvous-end
                                                                                 :lower-bound 0.01
                                                                                 :upper-bound 20))
                                            :end-constraints
                                            (list (odo:make-state-constraint
                                                   (odo:agent-separation glider-1 glider-2 :max 10.0)))))
           (communicate (odo:make-episode :name "communicate"
                                          :start-event rendezvous-end
                                          :end-event communicate-end
                                          :temporal-constraint (odo:make-constraint
                                                                (odo:simple-temporal rendezvous-end
                                                                                    communicate-end
                                                                                    :lower-bound 5
                                                                                    :upper-bound 5))
                                          :over-all-constraints
                                          (list (odo:make-state-constraint
                                                 (odo:odo-equal g1-velocity 0.0))
                                                (odo:make-state-constraint
                                                 (odo:odo-equal g2-velocity 0.0)))))
           (return-home (odo:make-episode :name "return-home"
                                          :start-event communicate-end
                                          :end-event end-event
                                          :temporal-constraint (odo:make-constraint
                                                                (odo:simple-temporal communicate-end
                                                                                    end-event
                                                                                    :lower-bound 0.01
                                                                                    :upper-bound 5000))
                                          :end-constraints
                                          (list (odo:make-state-constraint
                                                 (odo:geom-within glider-1 "region HOME"))
                                                (odo:make-state-constraint
                                                 (odo:geom-within glider-2 "region HOME")))))

           (mission-tc (odo:make-constraint (odo:simple-temporal start-event end-event
                                                                          :lower-bound 0.01
                                                                          :upper-bound 50)))
           (start-c-tc (odo:make-constraint (odo:simple-temporal start-event sample-c-start
                                                                          :lower-bound 0.001
                                                                          :upper-bound 5000)))
           (start-d-tc (odo:make-constraint (odo:simple-temporal start-event sample-d-start
                                                                          :lower-bound 0.001
                                                                          :upper-bound 5000)))
           )

      (odo:state-space-add! it (list end-event sample-c-start sample-c-end sample-d-start sample-d-end
                                     rendezvous-end communicate-end glider-1 glider-2 g1-velocity
                                     g2-velocity))
      (odo:add-goal-episode! it sample-c)
      (odo:add-goal-episode! it sample-d)
      (odo:add-goal-episode! it rendezvous-g1)
      (odo:add-goal-episode! it rendezvous-g2)
      (odo:add-goal-episode! it communicate)
      (odo:add-goal-episode! it return-home)
      (odo:add-constraint! it mission-tc)
      (odo:add-constraint! it start-c-tc)
      (odo:add-constraint! it start-d-tc))))

(defun make-parallel-samples-test-state-plans ()
  (let* ((start-event (odo:make-event :value 0 :name "start-event"))
         (glider-1 (odo:make-state-variable '(real) :name "glider1"))
         (glider-2 (odo:make-state-variable '(real) :name "glider2"))
         (g1-velocity (odo:make-state-variable '(real) :name "glider1.velocity"))
         (g2-velocity (odo:make-state-variable '(real) :name "glider2.velocity"))

         (exogenous-plan (make-exogenous-state-plan start-event glider-1 glider-2))
         (goal-plan (make-goal-state-plan start-event glider-1 glider-2 g1-velocity g2-velocity)))
    (values exogenous-plan goal-plan)))

(defun export-state-plans (exo-file goal-file)
  (multiple-value-bind (exo goal) (make-parallel-samples-test-state-plans)
    (odo:serialize-to-file exo exo-file :if-does-not-exist :create :if-exists :overwrite)
    (odo:serialize-to-file goal goal-file :if-does-not-exist :create :if-exists :overwrite)))


;; To generate state plans
;;(in-package :magellan-executive/test)
;; (export-state-plans #p"/home/lisp/common-lisp/magellan-executive/test/parallel-samples-exo-plan.json" #p"/home/lisp/common-lisp/magellan-executive/test/parallel-samples-goal-plan.json")
