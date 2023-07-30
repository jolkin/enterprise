(uiop:define-package #:kirk-v2/dispatcher
  (:use #:cl)
  (:local-nicknames (#:alex #:alexandria)
                    (#:benchmark #:trivial-benchmark)
                    (#:doc #:40ants-doc)
                    (#:exec #:mtk-executive)
                    (#:queue #:safe-queue)
                    (#:sched #:kirk-v2/scheduler)
                    (#:tn #:temporal-networks)
                    (#:time #:local-time))
  (:export #:dynamic-dispatcher
           #:benchmarking-dynamic-dispatcher
           #:dispatch-driver
           #:mtk-executive-event-driver

           ;; dispatcher methods
           #:run-dispatcher
           #:observe-event!
           #:observations-of
           #:execute-now!
           #:confirm-execution!
           #:waiting?
           #:all-events
           #:commitments
           #:set-start-timestamp
           #:start-timestamp-of
           #:done-p))

(in-package #:kirk-v2/dispatcher)

(defconstant +double-inf+ float-features:double-float-positive-infinity)
(defconstant +double-negative-inf+ float-features:double-float-negative-infinity)
