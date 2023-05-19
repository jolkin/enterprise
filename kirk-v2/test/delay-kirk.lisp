(uiop:define-package #:kirk-v2-tests/delay-kirk
    (:use #:cl
          #:cl-ppcre
          #:fiveam
          #:kirk-v2
          #:mtk-executive
          #:rmpl))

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

(defun in-bounds? (num lower upper)
  (and (>= num lower)
       (<= num upper)))

(defun noop (&key start-event-id end-event-id)
  (declare (ignore start-event-id end-event-id))
  (cons "bash" (list "-c" ":")))

;; (fiveam:def-test morning-lecture-rmpl ()
;;   ;; confirm that Kirk can parse the morning lecture RMPL and dispatch events at reasonable times
;;   (let* ((rmpl:*environment* (rmpl:make-environment))
;;          (clock (mtk-executive:make-clock :simulated-clock))
;;          (start-timestamp (mtk-executive:clock-timestamp clock))
;;          (history (make-hash-table :test 'equal)))

;;     (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/morning-lecture/script.rmpl"))

;;     ;; use the callback to track when events were dispatched
;;     (flet ((kirk-callback (context message)
;;              (declare (ignore context))
;;              (let* ((event-timestamp (mtk-executive:time-of message))
;;                     (elapsed-time (mtk-executive:seconds-elapsed start-timestamp event-timestamp)))
;;                (when (and (typep message 'mtk-executive:event-executed-message)
;;                           (rmpl/utils/is-rmpl-event-p:is-rmpl-event-p (mtk-executive:event-name-of message)))
;;                  ;; (format t "~%~A dispatched at ~A seconds~%" (mtk-executive:event-name-of message) elapsed-time)
;;                  (setf (gethash (mtk-executive:event-name-of message) history) elapsed-time)))))

;;       (let* ((child-executive (make-instance 'subprocess-executive :command #'noop))
;;              (kirk (make-instance 'kirk-v2:kirk-executive
;;                                   :child-executive child-executive
;;                                   :clock clock
;;                                   :dynamic-p t
;;                                   :simulate-p t
;;                                   :verbose nil))
;;              (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
;;                                        :env rmpl:*environment*
;;                                        :function-args ()
;;                                        :function-designator (find-symbol (string :main)
;;                                                                          (rmpl/package:find-package :morning-lecture))))
;;              (kirk-model (make-instance 'mtk-executive::rmpl-model
;;                                         :env rmpl:*environment*
;;                                         :model (find-symbol (string :test-model)
;;                                                             (rmpl/package:find-package :morning-lecture))))

;;              (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
;;                                        :env rmpl:*environment*
;;                                        :initial-state ()))
;;              (kirk-context (mtk-executive:make-execution-context
;;                             kirk kirk-model kirk-goal kirk-init #'kirk-callback))
;;              (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
;;              (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))

;;         (mtk-executive:execute-plan! kirk-context kirk-plan)
;;         ;; don't let the tests exit just because `execute-plan!' is running on a different thread
;;         (sleep 1)

;;         (is-true (in-bounds? (gethash "+SHOWER::START+" history) 0 1) "Shower starts on time")
;;         (is-true (in-bounds? (gethash "+SHOWER::END+" history) 5 6) "Shower ends on time")
;;         (is-true (equal (gethash "+REVIEW-SCHEDULING-NOTES::START+" history)
;;                         (gethash "+SHOWER::END+" history))
;;                  "Start reviewing scheduling notes after showering")
;;         (is-true (equal (gethash "+EAT-BREAKFAST::START+" history)
;;                         (gethash "+SHOWER::END+" history))
;;                  "Start breakfast after showering")
;;         (is-true (in-bounds? (gethash "+REVIEW-SCHEDULING-NOTES::END+" history) 15 16)
;;                  "10 minutes of reviewing scheduling notes")
;;         (is-true (equal (gethash "+REVIEW-SCHEDULING-NOTES::END+" history)
;;                         (gethash "+REVIEW-PLANNING-NOTES::START+" history))
;;                  "Start reviewing planning notes next")
;;         (is-true (in-bounds? (gethash "+EAT-BREAKFAST::END+" history) 20 21)
;;                  "15 mins of breakfast")
;;         (is-true (in-bounds? (gethash "+REVIEW-PLANNING-NOTES::END+" history) 25 26)
;;                  "10 mins to review planning notes")
;;         (is-true (equal (gethash "+REVIEW-PLANNING-NOTES::END+" history)
;;                         (gethash "+PACK-BAG::START+" history))
;;                  "Start packing after reviewing notes")
;;         (is-true (in-bounds? (gethash "+PACK-BAG::END+" history) 30 31)
;;                  "5 mins to pack bag")
;;         (is-true (equal (gethash "+PACK-BAG::END+" history)
;;                         (gethash "+BIKE-TO-LECTURE::START+" history))
;;                  "Head out after finished packing")
;;         (is-true (in-bounds? (gethash "+BIKE-TO-LECTURE::END+" history) 45 46)
;;                  "15 mins to bike to lecture")))))

;; (fiveam:def-test office-coffee-rmpl ()
;;   ;; confirm that Kirk can parse RMPL with contingent events
;;   (let* ((rmpl:*environment* (rmpl:make-environment))
;;          (clock (mtk-executive:make-clock :simulated-clock))
;;          (start-timestamp (mtk-executive:clock-timestamp clock))
;;          (history (make-hash-table :test 'equal)))

;;     (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/office-coffee/script.rmpl"))

;;     ;; use the callback to track when events were dispatched
;;     (flet ((kirk-callback (context message)
;;              (declare (ignore context))
;;              (let* ((event-timestamp (mtk-executive:time-of message))
;;                     (elapsed-time (mtk-executive:seconds-elapsed start-timestamp event-timestamp)))
;;                (when (and (typep message 'mtk-executive:event-executed-message)
;;                           (rmpl/utils/is-rmpl-event-p:is-rmpl-event-p (mtk-executive:event-name-of message)))
;;                  ;; (format t "~%~A dispatched at ~A seconds~%" (mtk-executive:event-name-of message) elapsed-time)
;;                  (setf (gethash (mtk-executive:event-name-of message) history) elapsed-time)))))

;;       (let* ((child-executive (make-instance 'subprocess-executive :command #'noop))
;;              (kirk (make-instance 'kirk-v2:kirk-executive
;;                                   :child-executive child-executive
;;                                   :clock clock
;;                                   :dynamic-p t
;;                                   :simulate-p t
;;                                   :verbose nil))
;;              (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
;;                                        :env rmpl:*environment*
;;                                        :function-args ()
;;                                        :function-designator (find-symbol (string :main)
;;                                                                          (rmpl/package:find-package :office-coffee))))
;;              (kirk-model (make-instance 'mtk-executive::rmpl-model
;;                                         :env rmpl:*environment*
;;                                         :model (find-symbol (string :test-model)
;;                                                             (rmpl/package:find-package :office-coffee))))

;;              (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
;;                                        :env rmpl:*environment*
;;                                        :initial-state ()))
;;              (kirk-context (mtk-executive:make-execution-context
;;                             kirk kirk-model kirk-goal kirk-init #'kirk-callback))
;;              (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
;;              (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))

;;         (mtk-executive:execute-plan! kirk-context kirk-plan)
;;         ;; don't let the tests exit just because `execute-plan!' is running on a different thread
;;         (sleep 1)

;;         (is-true (in-bounds? (gethash "+BREW-COFFEE::START+" history) 0 1) "Mr. Coffee starts on time")
;;         ))))

;; (fiveam:def-test hw-demo-rmpl ()
;;   ;; confirm that Kirk can parse the morning lecture RMPL and dispatch events at reasonable times
;;   (let* ((rmpl:*environment* (rmpl:make-environment))
;;          (clock (mtk-executive:make-clock :simulated-clock))
;;          (start-timestamp (mtk-executive:clock-timestamp clock))
;;          (history (make-hash-table :test 'equal)))

;;     (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/evas/hw-demo1.rmpl"))

;;     ;; use the callback to track when events were dispatched
;;     (flet ((kirk-callback (context message)
;;              (declare (ignore context))
;;              (let* ((event-timestamp (mtk-executive:time-of message))
;;                     (elapsed-time (mtk-executive:seconds-elapsed start-timestamp event-timestamp)))
;;                (when (and (typep message 'mtk-executive:event-executed-message)
;;                           (rmpl/utils/is-rmpl-event-p:is-rmpl-event-p (mtk-executive:event-name-of message)))
;;                  (setf (gethash (mtk-executive:event-name-of message) history) elapsed-time)))))

;;       (let* ((child-executive (make-instance 'subprocess-executive :command #'noop))
;;              (kirk (make-instance 'kirk-v2:kirk-executive
;;                                   :child-executive child-executive
;;                                   :clock clock
;;                                   :dynamic-p t
;;                                   :simulate-p t
;;                                   :verbose nil))
;;              (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
;;                                        :env rmpl:*environment*
;;                                        :function-args ()
;;                                        :function-designator (find-symbol (string :main)
;;                                                                          (rmpl/package:find-package :hw-demo))))
;;              (kirk-model (make-instance 'mtk-executive::rmpl-model
;;                                         :env rmpl:*environment*
;;                                         :model (find-symbol (string :test-model)
;;                                                             (rmpl/package:find-package :hw-demo))))

;;              (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
;;                                        :env rmpl:*environment*
;;                                        :initial-state ()))
;;              (kirk-context (mtk-executive:make-execution-context
;;                             kirk kirk-model kirk-goal kirk-init #'kirk-callback))
;;              (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
;;              (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))

;;         (mtk-executive:execute-plan! kirk-context kirk-plan)
;;         ;; don't let the tests exit just because `execute-plan!' is running on a different thread
;;         (sleep 1)

;;         (is-true (in-bounds? (gethash "+HOME-TO-START::START+" history) 0 1) "Arm immediately moves")))))

(fiveam:def-test hw-demo-rmpl ()
  ;; confirm that Kirk can parse the morning lecture RMPL and dispatch events at reasonable times
  (let* ((rmpl:*environment* (rmpl:make-environment))
         (clock (mtk-executive:make-clock :simulated-clock))
         (start-timestamp (mtk-executive:clock-timestamp clock))
         (history (make-hash-table :test 'equal)))

    (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/evas/hw-demo1.rmpl"))

    ;; use the callback to track when events were dispatched
    (flet ((kirk-callback (context message)
             (declare (ignore context))
             (let* ((event-timestamp (mtk-executive:time-of message))
                    (elapsed-time (mtk-executive:seconds-elapsed start-timestamp event-timestamp)))
               (when (and (typep message 'mtk-executive:event-executed-message)
                          (rmpl/utils/is-rmpl-event-p:is-rmpl-event-p (mtk-executive:event-name-of message)))
                 (setf (gethash (mtk-executive:event-name-of message) history) elapsed-time)))))

      (let* ((child-executive (make-instance 'subprocess-executive :command #'noop))
             (kirk (make-instance 'kirk-v2:kirk-executive
                                  :child-executive child-executive
                                  :clock clock
                                  :dynamic-p t
                                  :simulate-p t
                                  :verbose nil))
             (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                       :env rmpl:*environment*
                                       :function-args ()
                                       :function-designator (find-symbol (string :main)
                                                                         (rmpl/package:find-package :hw-demo))))
             (kirk-model (make-instance 'mtk-executive::rmpl-model
                                        :env rmpl:*environment*
                                        :model (find-symbol (string :test-model)
                                                            (rmpl/package:find-package :hw-demo))))

             (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                       :env rmpl:*environment*
                                       :initial-state ()))
             (kirk-context (mtk-executive:make-execution-context
                            kirk kirk-model kirk-goal kirk-init #'kirk-callback))
             (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
             (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))

        (mtk-executive:execute-plan! kirk-context kirk-plan)
        ;; don't let the tests exit just because `execute-plan!' is running on a different thread
        (sleep 1)

        (is-true (in-bounds? (gethash "+HOME-TO-START::START+" history) 0 1) "Arm immediately moves")))))

(fiveam:def-test astronaut-rmpl ()
  ;; confirm that Kirk can parse the morning lecture RMPL and dispatch events at reasonable times
  (let* ((rmpl:*environment* (rmpl:make-environment))
         (clock (mtk-executive:make-clock :simulated-clock))
         (start-timestamp (mtk-executive:clock-timestamp clock))
         (history (make-hash-table :test 'equal)))

    (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/evas/scenario1-rover.rmpl"))

    ;; use the callback to track when events were dispatched
    (flet ((kirk-callback (context message)
             (declare (ignore context))
             (let* ((event-timestamp (mtk-executive:time-of message))
                    (elapsed-time (mtk-executive:seconds-elapsed start-timestamp event-timestamp)))
               (when (and (typep message 'mtk-executive:event-executed-message)
                          (rmpl/utils/is-rmpl-event-p:is-rmpl-event-p (mtk-executive:event-name-of message)))
                 (setf (gethash (mtk-executive:event-name-of message) history) elapsed-time)))))

      (let* ((child-executive (make-instance 'subprocess-executive :command #'noop))
             (kirk (make-instance 'kirk-v2:kirk-executive
                                  :child-executive child-executive
                                  :clock clock
                                  :dynamic-p t
                                  :simulate-p t
                                  :verbose nil))
             (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                       :env rmpl:*environment*
                                       :function-args ()
                                       :function-designator (find-symbol (string :main)
                                                                         (rmpl/package:find-package :scenario1))))
             (kirk-model (make-instance 'mtk-executive::rmpl-model
                                        :env rmpl:*environment*
                                        :model (find-symbol (string :test-model)
                                                            (rmpl/package:find-package :scenario1))))

             (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                       :env rmpl:*environment*
                                       :initial-state ()))
             (kirk-context (mtk-executive:make-execution-context
                            kirk kirk-model kirk-goal kirk-init #'kirk-callback))
             (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
             (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))

        (mtk-executive:execute-plan! kirk-context kirk-plan)
        ;; don't let the tests exit just because `execute-plan!' is running on a different thread
        (sleep 1)

        (is-true (in-bounds? (gethash "+HOME-TO-START::START+" history) 0 1) "Arm immediately moves")))))

;; (fiveam:def-test glider-rmpl ()
;;   (let* ((rmpl:*environment* (rmpl:make-environment))
;;          (clock (mtk-executive:make-clock :simulated-clock))
;;          (start-timestamp (mtk-executive:clock-timestamp clock))
;;          (history (make-hash-table :test 'equal)))

;;     (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/glider/script.rmpl"))

;;     ;; use the callback to track when events were dispatched
;;     (flet ((kirk-callback (context message)
;;              (let* ((event-timestamp (mtk-executive:time-of message))
;;                     (elapsed-time (mtk-executive:seconds-elapsed start-timestamp event-timestamp)))
;;                (when (typep message 'mtk-executive:event-executed-message)
;;                  (format t "~%~A dispatched at ~A~%" (mtk-executive:event-name-of message) elapsed-time)
;;                  (setf (gethash (mtk-executive:event-name-of message) history) elapsed-time)))))

;;       (let* ((child-executive (make-instance 'echo-executive))
;;              (kirk (make-instance 'kirk-v2:kirk-executive
;;                                   :child-executive child-executive
;;                                   :clock clock
;;                                   :dynamic-p t
;;                                   :simulate-p t
;;                                   :verbose nil))

;;              (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
;;                                        :env rmpl:*environment*
;;                                        :function-designator (find-symbol (string :main)
;;                                                                          (rmpl/package:find-package :glider))
;;                                        :initial-state "glider::start-state"))

;;              (kirk-model (make-instance 'mtk-executive::rmpl-model
;;                                         :env rmpl:*environment*
;;                                         :model (find-symbol (string :test-model)
;;                                                             (rmpl/package:find-package :glider))))

;;              (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
;;                                        :env rmpl:*environment*
;;                                        :initial-state ()))

;;              (kirk-context (mtk-executive:make-execution-context
;;                             kirk kirk-model kirk-goal kirk-init #'kirk-callback))

;;              (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))

;;              (kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner)))

;;         (mtk-executive:execute-plan! kirk-context kirk-plan)))))
