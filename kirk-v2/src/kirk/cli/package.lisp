(uiop:define-package #:kirk-v2/cli
  (:use #:cl
        #:cl-json
        #:cl-yaml
        #:clingon
        #:kirk-v2
        #:mtk-executive
        #:mtk-executive-hunchentoot)
  (:import-from :alexandria :if-let)
  (:local-nicknames (#:sched #:kirk-v2/scheduler))
  (:export #:main))

(in-package #:kirk-v2/cli)
