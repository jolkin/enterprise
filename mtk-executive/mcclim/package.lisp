(uiop:define-package #:mtk-executive-mcclim/presentation-types
    (:use #:clim-lisp)
  (:export #:executive-class)
  (:local-nicknames (#:exec #:mtk-executive)))

(uiop:define-package #:mtk-executive-mcclim/clim-executive
    (:use #:clim-lisp
          #:mtk-executive-mcclim/presentation-types)
  (:export #:clim-executive)
  (:local-nicknames (#:exec #:mtk-executive)))

(uiop:define-package #:mtk-executive-mcclim/context-frame
    (:use #:clim-lisp
          #:mtk-executive-mcclim/presentation-types)
  (:export #:context-frame
           #:make-context-and-frame)
  (:local-nicknames (#:exec #:mtk-executive)))

(defpackage #:mtk-executive-mcclim/select-file
  (:use :clim-lisp :clim :clim-sys)
  (:export #:select-file #:file-selector #:list-directory #:list-places #:list-devices))

(uiop:define-package #:mtk-executive-mcclim
    (:use #:clim-lisp
          #:mtk-executive-mcclim/presentation-types
          #:mtk-executive-mcclim/select-file)
  (:export #:run-app)
  (:local-nicknames (#:exec #:mtk-executive)))
