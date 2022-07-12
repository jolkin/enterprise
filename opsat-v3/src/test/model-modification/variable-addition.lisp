(uiop:define-package #:opsat-v3/test/model-modification/variable-addition
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/model-modification/variable-addition)

(def-suite :opsat-v3/model-modification/variable-addition :in :opsat-v3)
(in-suite :opsat-v3/model-modification/variable-addition)

(test variable-addition
  (let* ((csp (odo:make-csp))
         (x (odo:make-variable 'integer :name :x :min 0 :max 2))
         (y (odo:make-variable 'integer :name :y :min 0 :max 2))
         solver
         sol
         (first-p t))
    (odo:state-space-add! csp x)
    (setf solver (make-csp-solver csp
                                  :model-modification-callback
                                  (lambda (incumbent utility)
                                    (declare (ignore utility))
                                    (when first-p
                                      (setf first-p nil)
                                      (odo:state-space-add! incumbent y)))))
    (setf sol (next-solution solver))
    (is (odo:assigned-p (odo:state-space-get sol :x)))
    (is (odo:assigned-p (odo:state-space-get sol :y)))))

(test variable-addition-2
  (let* ((csp (odo:make-csp))
         (x (odo:make-variable 'integer :name :x :min 0 :max 2))
         (y (odo:make-variable 'integer :name :y :min 2 :max 4))
         solver
         sol
         (first-p t))
    (odo:state-space-add! csp x)
    (setf solver (make-csp-solver csp
                                  :model-modification-callback
                                  (lambda (incumbent utility)
                                    (declare (ignore utility))
                                    (when first-p
                                      (setf first-p nil)
                                      (odo:state-space-add! incumbent y)
                                      (odo:add-constraint! incumbent
                                                       (odo:make-constraint
                                                        (odo:equal (odo:state-space-get incumbent :x) y)))))))
    (setf sol (next-solution solver))
    (is (odo:assigned-p (odo:state-space-get sol :x)))
    (is (= 2 (odo:assigned-value (odo:state-space-get sol :x))))
    (is (odo:assigned-p (odo:state-space-get sol :y)))
    (is (= 2 (odo:assigned-value (odo:state-space-get sol :y))))))
