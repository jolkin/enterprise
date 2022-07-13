;;;; mtk-mcclim-dot smoke tests
;;;;
;;;; This file is part of mtk-mcclim-dot. See README.md and LICENSE for more
;;;; information.

(cl:in-package #:mtk-mcclim-dot.test)

(def-test edge-label-1 (:suite :mtk-mcclim-dot)
  (mcclim-raster-image:with-output-to-raster-image-file
      (s (asdf:system-relative-pathname :mtk-mcclim-dot "mtk-mcclim-dot/edge-label-1.png"))
    (clim:surrounding-output-with-border (s :background clim:+white+)
      (clim:format-graph-from-roots
       '(a)
       (lambda (obj stream)
         (clim:surrounding-output-with-border (stream :shape :rounded)
           (princ obj stream)))
       (lambda (obj)
         (cdr (assoc obj '((a b) (b c)))))
       :stream s
       :arc-drawer (make-instance 'mtk-mcclim-dot:dot-arc-drawer
                                  :edge-label-printer
                                  (lambda (drawer stream from to)
                                    (declare (ignore drawer to))
                                    (ecase from
                                      (a
                                       (format stream "A to B~%A"))
                                      (b
                                       (format stream "B to C~%D")))))
       :orientation :vertical
       :graph-type :dot-digraph
       :merge-duplicates t))))
