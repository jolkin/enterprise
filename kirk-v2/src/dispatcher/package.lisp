(uiop:define-package #:kirk-v2/dispatcher
  (:use #:cl)
  (:local-nicknames (#:alex #:alexandria)
                    (#:doc #:40ants-doc)
                    (#:exec #:mtk-executive)
                    (#:queue #:safe-queue)
                    (#:sched #:kirk-v2/scheduler)
                    (#:tn #:temporal-networks)
                    (#:time #:local-time))
  (:export #:dynamic-dispatcher
           #:simulated-dispatcher
           #:run-dispatcher
           #:observe-event!
           #:execute-now!
           #:confirm-execution!
           #:waiting?
           #:all-events
           #:commitments
           #:set-start-timestamp))

(in-package #:kirk-v2/dispatcher)
