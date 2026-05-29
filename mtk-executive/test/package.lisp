(uiop:define-package #:mtk-executive-test
    (:use #:cl)
  (:local-nicknames (#:exec #:mtk-executive)
                    (#:toot-exec #:mtk-executive-hunchentoot)
                    (#:drakma-exec #:mtk-executive-drakma)
                    (#:toot #:hunchentoot)
                    (#:para #:parachute)
                    (#:mock #:mockingbird)))

(in-package #:mtk-executive-test)
