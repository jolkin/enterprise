(uiop:define-package #:kirk-v2/cli
  (:use #:cl
        #:cl-json
        #:cl-yaml
        #:clingon
        #:kirk-v2
        #:mtk-executive
        #:mtk-executive-hunchentoot
        #:safe-queue)
  (:local-nicknames (#:alex #:alexandria)
                    (#:time #:local-time)
                    (#:disp #:kirk-v2/dispatcher)
                    (#:sched #:kirk-v2/scheduler))
  (:export #:main))

(in-package #:kirk-v2/cli)
