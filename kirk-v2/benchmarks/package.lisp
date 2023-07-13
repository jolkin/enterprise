(uiop:define-package #:kirk-v2/benchmarks
    (:use #:cl
          #:iterate
          #:kirk-v2
          #:rmpl
          #:%kirk-v2/scheduler/dynamic)
    (:local-nicknames (#:alex #:alexandria)
                      (#:bt #:bordeaux-threads)
                      (#:benchmark #:trivial-benchmark)
                      (#:time #:local-time)

                      (#:utils #:%kirk-v2/scheduler/utils)
                      (#:sched #:kirk-v2/scheduler)
                      (#:disp #:kirk-v2/dispatcher)
                      (#:tc #:temporal-controllability)
                      (#:tn #:temporal-networks)
                      (#:exec #:mtk-executive))
    (:export #:run))

(in-package #:kirk-v2/benchmarks)

(defconstant +inf+ float-features:double-float-positive-infinity)
(defconstant +-inf+ float-features:double-float-negative-infinity)
