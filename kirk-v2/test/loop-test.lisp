(uiop:define-package #:kirk-v2-tests/loop-test
    (:use #:cl
          #:alexandria
          #:kirk-v2)
  (:import-from #:fiveam
                #:is))

(in-package #:kirk-v2-tests/loop-test)

(defclass my-model-executive (mtk-executive:echo-executive)
  ((events
    :initform (safe-queue:make-queue))))

(defclass my-model-dispatcher ()
  ((executive
    :initarg :executive)
   (context
    :initarg :context
    :reader context-of)))

(defmethod mtk-executive:simple-executive-make-dispatcher ((executive my-model-executive) context)
  (make-instance 'my-model-dispatcher
                 :executive executive
                 :context context))

(defmethod mtk-executive:execute-plan! ((dispatcher my-model-dispatcher) plan &key)
  (is-true (string= "test/directory" (rmpl:model-file-path (rmpl:get-model (mtk-executive::rmpl-model-of (mtk-executive:model-of (context-of dispatcher))))))))


(fiveam:def-suite :kirk-v2-tests/loop-test :in :kirk-v2)

(fiveam:in-suite :kirk-v2-tests/loop-test)

(defun ht-to-list (ht)
  (loop for key being the hash-keys of ht collect (gethash key ht)))

(fiveam:def-test loop-test ()

  (let ((rmpl:*environment* (rmpl:make-environment)))
    ;;(is-true nil "test ran")
    (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/loop-test.rmpl"))
    ;;(is-true (find-symbol (string :test-model) (rmpl/package:find-package :cogrob)) "could not find model")
    (let* (
           (child-executive (make-instance 'my-model-executive))
           ;;(p (rmpl/package:find-package :morning-lecture))
           (kirk (make-instance 'kirk-v2:kirk-executive :child-executive child-executive))
           ;;(magellan (make-instance 'magellan-executive:magellan-executive))
           (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                     :env rmpl:*environment*
                                     :initial-state (find-symbol (string :start-state)
                                                                 (rmpl/package:find-package :loop-test))))
           (init-ht (rmpl/initial-states::initial-state-objects-ht
                     (rmpl:get-initial-state (mtk-executive::initial-state-of kirk-init))))

           (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                     :env rmpl:*environment*
                                     :function-args (ht-to-list init-ht)
                                     :function-designator (find-symbol (string :main)
                                                                       (rmpl/package:find-package :loop-test))))
           (kirk-model (make-instance 'mtk-executive::rmpl-model
                                      :env rmpl:*environment*
                                      :model (find-symbol (string :test-model)
                                                          (rmpl/package:find-package :loop-test))))


           (kirk-context (mtk-executive:make-execution-context
                          kirk kirk-model kirk-goal kirk-init (lambda (context event)
                                                                (print event))))
           (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
           (kirk-plan (car (mtk-executive:simple-executive-planner-next-plans kirk-planner)))
           (empty-check (break "look at state plan")))
      (print "finished expanding!"))))
