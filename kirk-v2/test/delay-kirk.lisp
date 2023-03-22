(uiop:define-package #:kirk-v2-tests/delay-kirk
    (:use #:cl
          #:cl-ppcre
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

(fiveam:def-test morning-lecture-rmpl ()
  ;; confirm that Kirk can parse the morning lecture RMPL and dispatch events at reasonable times
  (let* ((rmpl:*environment* (rmpl:make-environment))
         ;; TODO switch to a simulated clock?
         (clock (mtk-executive:make-clock :wall-clock))
         (start-timestamp (mtk-executive:clock-timestamp clock))
         (history (make-hash-table :test 'equal)))

    (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/morning-lecture/script.rmpl"))

    ;; use the callback to track when events were dispatched
    (flet ((kirk-callback (context message)
             (let* ((event-timestamp (mtk-executive:time-of message))
                    (elapsed-time (mtk-executive:seconds-elapsed start-timestamp event-timestamp)))
               (when (typep message 'mtk-executive:event-executed-message)
                 (format t "~%~A dispatched at ~A~%" (mtk-executive:event-name-of message) elapsed-time)
                 (setf (gethash (mtk-executive:event-name-of message) history) elapsed-time)))))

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

        (mtk-executive:execute-plan! kirk-context kirk-plan)
        ))))
