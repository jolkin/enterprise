(uiop:define-package #:mtk-executive/doc
    (:use #:cl)
  (:export #:generate-docs))

(in-package #:mtk-executive/doc)

(defun generate-docs ()
  (40ants-doc/builder:update-asdf-system-docs mtk-executive::@mtk-executive :mtk-executive
                                              :clean-urls nil))
