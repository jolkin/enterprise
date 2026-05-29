(uiop:define-package #:magellan-executive
    (:use #:cl
          #:magellan-executive
          #:mtk-executive
          ;; #:odo
          )
  (:local-nicknames (#:exec #:mtk-executive)
                    (#:dex #:dexador))
  (:export #:magellan-executive))

(in-package #:magellan-executive)
