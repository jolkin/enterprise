(uiop:define-package #:kirk-v2-tests/early-timing-test
    (:use #:cl
          #:fiveam
          #:kirk-v2
          #:mtk-executive
          #:kirk-v2-tests
          #:kirk-v2/scheduler)
      (:local-nicknames (#:utils #:%kirk-v2/scheduler/utils)
                      (#:sched #:kirk-v2/scheduler)
                      (#:disp #:kirk-v2/dispatcher)
                      (#:tc #:temporal-controllability)
                      (#:tn #:temporal-networks)
                      (#:exec #:mtk-executive))

  )

(in-package #:kirk-v2-tests/early-timing-test)

(fiveam:def-suite :kirk-v2-tests/early-timing-test :in :kirk-v2)

(fiveam:in-suite :kirk-v2-tests/early-timing-test)

(fiveam:def-test test-pipeline ()
  ;;(break "testing")
  (let* ((state-plan (make-rh-coffee-plan "test morning coffee"))
         (known-correct-early-times (list (cons 'kirk-v2-tests::start 5) ;;adding this because its easier than explicitly excluding it even though we don't care about this case
                                          (cons 'kirk-v2-tests::COFFEE-START 0)
                                          (cons 'kirk-v2-tests::get-mug 5)
                                          (cons 'kirk-v2-tests::COFFEE-READY 10)
                                          (cons 'kirk-v2-tests::GET-COFFEE 15)
                                          (cons 'kirk-v2-tests::MEETING-START 20))))
    ;;(break "has state plan")
    (dolist (ev (odo:state-plan-event-list state-plan))
      (let ((early-time (abs (earliest-timing state-plan ev)))
            (known-correct-time (alexandria:assoc-value known-correct-early-times
                                                        (odo:name ev) :test #'equal)))
        ;;(break "~S : correct - ~S vs ~S" (odo:name ev) known-correct-time early-time)
        (is-true (= known-correct-time early-time))))))

(defun earliest-timing (state-plan target-event)
  ;;Take all shortest paths to the start event of the state plan
  ;;go through state plan constraints to the find the constraints that link the start event of target episode to any event in the state plan
  ;;Take the maximum time of all of the lower bounds of these events, and add whatever lower bound comes from their resultant constraint
  ;;This gives us the earliest point in time that this event can be scheduled
  ;;return this value (because if its less than our horizon we want to add it to our state plan for opsat

  (let* ((d-graph (utils::make-distance-graph-from-state-plan state-plan :augmentedp nil))
        (start-event (odo:start-event state-plan))
        ;;(target-event (odo:start-event target-episode))
         (apsp-ver (utils::apsp-graph d-graph)))
    ;;(break "apsp check")
    (utils::distance apsp-ver (utils::event-index apsp-ver target-event)
                     (utils::event-index apsp-ver start-event)))

  )
