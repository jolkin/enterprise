(uiop:define-package #:kirk-v2-tests/delay-kirk
    (:use #:cl
          #:fiveam
          #:kirk-v2
          #:mtk-executive))

(in-package #:kirk-v2-tests/delay-kirk)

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

(fiveam:def-suite :kirk-v2-tests/delay-kirk :in :kirk-v2)
(fiveam:in-suite :kirk-v2-tests/delay-kirk)

(fiveam:def-test delay-kirk ()
  (let* ((rmpl:*environment* (rmpl:make-environment))
         (clock (mtk-executive:make-clock :wall-clock))
         (start-timestamp (mtk-executive:clock-timestamp clock)))
    (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/morning-lecture/script.rmpl"))

    (flet ((kirk-callback (context message)
             (progn
               (print "Message received")
               (if (typep message 'mtk-executive:event-executed-message)
                   (print (mtk-executive:event-name-of message))
                   (print message))
               (format t "at ~A seconds~%"
                       (mtk-executive:seconds-elapsed start-timestamp (mtk-executive:time-of message))))))

      (let* ((child-executive (make-instance 'echo-executive))
             (kirk (make-instance 'kirk-v2:kirk-executive
                                  :child-executive child-executive
                                  :clock clock
                                  :dynamic-p t
                                  :verbose nil))
             (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                       :env rmpl:*environment*
                                       :function-args ()
                                       :function-designator (find-symbol (string :main)
                                                                         (rmpl/package:find-package :morning-lecture))))
             (kirk-model (make-instance 'mtk-executive::rmpl-model
                                        :env rmpl:*environment*
                                        :model (find-symbol (string :test-model)
                                                            (rmpl/package:find-package :morning-lecture))))

             (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                       :env rmpl:*environment*
                                       :initial-state ()))
             (kirk-context (mtk-executive:make-execution-context
                            kirk kirk-model kirk-goal kirk-init #'kirk-callback))
             (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
             (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))

        ;; (handler-bind ((error #'invoke-debugger)) (error kirk-plan))
        ;; TODO what can we do with the RMPL model? why does it seem like the state plan is being rebuilt?
        ;; (print (mtk-executive::rmpl-model-of kirk-model))
        ;; (print (find-symbol (string :test-model) (rmpl/package:find-package :morning-lecture)))
        ;; (print kirk-plan)

        (mtk-executive:execute-plan! kirk-context kirk-plan)
        ))))
