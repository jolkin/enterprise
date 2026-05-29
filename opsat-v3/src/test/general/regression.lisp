;;;; A place for regression tests that don't easily fit in anywhere else
;;;; currently.

(uiop:define-package #:opsat-v3/test/general/regression
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/general/regression)

(def-suite :opsat-v3/general/regression :in :opsat-v3)
(in-suite :opsat-v3/general/regression)

(test issue-66/simplified-radmax
  "path = 0, net <- {0,1}, config <- {0,1}, 0 <= bw <= 10
((path = 0) /\ (net = 0)) -> (elements = {0 11}, elements[config] = bw)

maximizing config

config is expected to be 1"
  (let* ((csp (odo:make-csp))
         (path (odo:make-integer-variable :min 0 :max 0 :name :path))
         (net (odo:make-integer-variable :min 0 :max 1 :name :net))
         (config (odo:make-integer-variable :min 0 :max 1 :name :config))
         (bw (odo:make-real-variable :min 0 :max 10 :name :bw))
         (cons (odo:make-constraint (odo:-> (odo:and (odo:equal path 0)
                                             (odo:equal net 0))
                                    (odo:element (list 0 11) config bw))))

         solution)
    (odo:state-space-add! csp  (list path net config bw))
    (odo:add-constraint! csp cons)
    (setf (odo:objective-function csp) config)
    (setf (odo:objective-goal csp) :maximize)
    (setf solution (optimal-solution (make-csp-solver csp
                                                      :search-method :branch-and-bound
                                                      :numeric-solver nil)))
    (is (= 1 (odo:assigned-value (odo:state-space-get solution :config))))))
