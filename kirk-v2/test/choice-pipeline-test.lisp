(uiop:define-package #:kirk-v2-tests/choice-test
    (:use #:cl
          #:fiveam
          #:kirk-v2
          #:mtk-executive
          #:magellan-executive)
  )

(in-package #:kirk-v2-tests/choice-test)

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

(defun print-json-ver (context message)
  (let* ((plan (plan-found-message-plan message))
         (rh (odo:planning-horizon plan))
         (goal-string (if (stringp plan) plan (odo:serialize-to-string plan)))
         (file-name "~/common-lisp/enterprise/kirk-v2/test/choice-test-state-plan-rh-w-magellan-at-.json"))
    (print "hit callback")
    ;;(break "hit callback")
    (with-open-file (str file-name
                           :direction :output
                           :if-exists :supersede
                           :if-does-not-exist :create)
        (format str goal-string))))

(fiveam:def-suite :kirk-v2-tests/choice-test :in :kirk-v2)

(fiveam:in-suite :kirk-v2-tests/choice-test)

;; NOTE this whole functionality needs to be redone when I better figure out
;; when it makes the most sense to add ALL variables to the state plan
;; doing it ad hoc feels bad
(defun grounded-to-state-spaces-mag (args state-plan)
  (mapcar (lambda (x)
            (state-space-class-conversion-mag state-plan x)) args))

;; NOTE DOCS: this function converts a grounded RMPL argument (specifically a class) to an odo state space
(defun state-space-class-conversion-mag (state-plan arg)
  (let* ((state-variable-list (mapcar (lambda (x)
                                       (c2mop:slot-value-using-class
                                        (class-of arg) arg x))
                                      (c2mop:class-slots (class-of arg))))
         (new-state-space (odo:make-state-space)))
    (dolist (var state-variable-list)
      (if (not (odo:state-space-get state-plan (odo:state-variable-name var) nil NIL))
      (odo:state-space-add! state-plan var)))
    state-variable-list))
    ;;(dolist (var state-variable-list)
    ;;  (odo:state-space-add! new-state-space var))
   ;; new-state-space))


(defun ht-to-list (ht)
  (loop for key being the hash-keys of ht collect (gethash key ht)))


(fiveam:def-test test-pipeline ()
  (let ((rmpl:*environment* (rmpl:make-environment)))
    ;;(is-true nil "test ran")
    (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/two-robot-square.rmpl"))
    ;;(is-true (find-symbol (string :test-model) (rmpl/package:find-package :glider)) "could not find model")
    (let* (
           (child-executive (make-instance 'my-model-executive))
           ;;(p (print (rmpl/package:find-package :glider)))

           ;;Create Magellan and Kirk instances
           (magellan (make-instance 'magellan-executive::magellan-executive))
           (kirk (make-instance 'kirk-v2:kirk-executive :child-executive magellan))

           (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                     :env rmpl:*environment*
                                     :initial-state (find-symbol (string :start-state)
                                                                 (rmpl/package:find-package :cogrob))))

           ;;Extract initial state of the world from RMPL
           (init-ht (rmpl/initial-states::initial-state-objects-ht
                     (rmpl:get-initial-state (mtk-executive::initial-state-of kirk-init))))
           (empty-print (print init-ht))

           ;;Create goal and model bsed off of initial state
           (kirk-goal (make-instance 'mtk-executive:rmpl-control-program-goal
                                     :env rmpl:*environment*
                                     :function-args (ht-to-list init-ht)
                                     :function-designator (find-symbol (string :main)
                                                                       (rmpl/package:find-package :cogrob))))
           (kirk-model (make-instance 'mtk-executive::rmpl-model
                                      :env rmpl:*environment*
                                      :model (find-symbol (string :test-model)
                                                          (rmpl/package:find-package :cogrob))))


           (json-ver (get-json-exo-plan kirk-init kirk-goal))
           (kirk-context (mtk-executive:make-execution-context
                          kirk kirk-model kirk-goal kirk-init 'print-json-ver
                          :callback-on-join-thread-p t))
           (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
           ;;First is for Marlyse integration
           ;;(uri "http://128.30.27.166:5000/execution/start")
           ;;(uri "http://18.30.149.211:5000/execution/start")
           ;;(empty-break (break "check context"))
           ;;(uri "http://128.30.25.175:5000/execution/start")
           (uri "http://128.31.37.94:5000/execution/start")
           ;;(uri "http://localhost:5000/execution/plan")
           (file-path (rmpl:model-file-path (rmpl:get-model (mtk-executive::rmpl-model-of kirk-model))))

           ;;Create context for magellan executive to interface with in callback function
           (magellan-context (mtk-executive:make-execution-context magellan file-path kirk-goal json-ver
                                                                   (lambda (context event) (print event))))

           (magellan-dispatcher (mtk-executive:simple-executive-make-dispatcher magellan magellan-context))
           (magellan-bridge-fn (lambda (qsp)
                                 (mtk-executive:execute-plan! magellan-dispatcher qsp :endpoint
                                                              uri)))

           ;;(empty-set (setf (kirk-v2/planner::planner-context-id kirk-planner) ""))
           ;;(kirk-plan (car (mtk-executive:simple-executive-planner-next-plans kirk-planner)));; :callback-preamble magellan-bridge-fn)))



           (child-dispatcher (mtk-executive:simple-executive-make-dispatcher child-executive kirk-context))
           (kirk-dispatcher (mtk-executive:simple-executive-make-dispatcher kirk kirk-context))
           (acceptor (make-instance 'mtk-executive-hunchentoot:executive-acceptor
                                    :executive kirk
                                    :prefix "/"
                                    :port 8888))
           (context-id (mtk-executive-hunchentoot::make-hunchentoot-context-from-exec-context acceptor kirk-context))
           ;;(empty-check (break "look at state plan"))
           ;;(json-ver (get-json-exo-plan kirk-init kirk-plan))
           (empty-3 (print "made planner"))
           (empty-con (print context-id))

           (empty-2 (print "made context"))
           )

      (with-slots (mtk-executive::planner) kirk-context
        (setf (mtk-executive::planner-preamble-of kirk-context) magellan-bridge-fn)
        (setf (kirk-v2/planner::planner-context-id mtk-executive::planner) context-id)
        (setf (kirk-v2/planner::planner-model-modification-preamble mtk-executive::planner) magellan-bridge-fn)

        ;;(break "starting planning")

      ;;(mtk-exe
        ;;(mtk-executive:start-planning! kirk-context)
        (hunchentoot:start acceptor)
        (mtk-executive:join-context kirk-context)))))


(defun get-init-val (odo-obj sym)
  (break "getting val")
  (car (cdr (odo:annotation-plist (slot-value odo-obj sym)))))

(defun get-json-exo-plan (rmpl-initial-state state-plan)
  "THIS FUNCTION IS SCUFFED
   Solely to be used for a magellan pipeline demo, we need a real generalized version of this later"

  (let* ((vars-hash (rmpl/initial-states::initial-state-objects-ht
                     (rmpl:get-initial-state
                      (mtk-executive::initial-state-of rmpl-initial-state))))
         (out-str "{"))
    (maphash (lambda (key val)

               (setf out-str
                   (format NIL "~a\"~a\":~a,"
                           out-str
                           (string-downcase (string key))
                           (mapcar (lambda (x) (odo::serialize-to-string x))
                                    (mapcar (lambda (x)
                                       (c2mop:slot-value-using-class
                                        (class-of val) val x))
                                      (c2mop:class-slots (class-of val)))))))
             vars-hash)
    (setf out-str (nsubstitute #\[ #\( out-str))
    (setf out-str (nsubstitute #\] #\) out-str))
    (setf out-str (ppcre:regex-replace-all "[  ]+" out-str ","))
    (concatenate 'string (remove #\Newline (remove #\, out-str :count 1 :from-end t)) "}")))






;;(def-suite :kirk-v2-test/empty-model :in :kirk-v2)
;;(in-suite :kirk-v2-test/empty-model)
