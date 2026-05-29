(uiop:define-package #:kirk-v2-tests/rh-kirk-dispatch
    (:use #:cl
          #:fiveam
          #:kirk-v2
          #:mtk-executive
          #:magellan-executive
          #:mtk-executive-hunchentoot
          #:anaphora)
  )

(in-package #:kirk-v2-tests/rh-kirk-dispatch)



(defun make-contingent-state-plan (state-plan-name)
  "Example state plan with two contingent episodes in sequence"
  (let* ((start-event (odo:make-event :value 0 :name 'start)))
    (aprog1 (odo:make-state-plan :name state-plan-name
                                 :start-event start-event)
      (let* ((ep1-start-event (odo:make-event :name 'ep1-start))
             (ep1-end-event (odo:make-event :name 'ep1-end :uncontrollable-p t))
             (ep2-start-event (odo:make-event :name 'ep2-start))
             (ep2-end-event (odo:make-event :name 'ep2-end :uncontrollable-p t))

             (ep1 (odo:make-episode :start-event ep1-start-event
                                    :end-event ep1-end-event
                                    :contingent-p t
                                    :temporal-constraint (odo:make-constraint
                                                          (odo:simple-temporal ep1-start-event
                                                                              ep1-end-event
                                                                              :lower-bound 5
                                                                              :upper-bound 10
                                                                              )
                                                          :contingent-p t)))
             (ep2 (odo:make-episode :start-event ep2-start-event
                                    :end-event ep2-end-event
                                    :contingent-p t
                                    :temporal-constraint (odo:make-constraint
                                    (odo:simple-temporal ep2-start-event
                                                         ep2-end-event
                                                         :lower-bound 5
                                                         :upper-bound 10
                                                         ) :contingent-p t)))
             (tc1 (odo:make-constraint (odo:simple-temporal start-event
                                                            ep1-start-event
                                                            :upper-bound 1)
                                       :name 'start-ep1-bound))
             (tc2 (odo:make-constraint (odo:simple-temporal ep1-end-event
                                                            ep2-start-event
                                                            :lower-bound 0
                                                            :upper-bound 1)
                                       :name 'episode-downtime-bound))
             (tc3 (odo:make-constraint (odo:simple-temporal start-event
                                                            ep2-end-event
                                                            :upper-bound 25)
                                       :name 'overall-time-bound))
             (tc4 (odo:make-constraint (odo:simple-temporal start-event
                                                            ep2-end-event)
                                       :name 'bonus-bound)))
        (odo:add-goal-episode! it ep1 ep2)
        (odo:add-constraint! it tc1)
        (odo:add-constraint! it tc2)
        (odo:add-constraint! it tc3)
        (odo:add-constraint! it tc4)))))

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

;;(defmethod mtk-executive:execute-plan! ((dispatcher my-model-dispatcher) plan &key)
;;  (format t ")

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

(defun noop (&key start-event-id end-event-id)
  (declare (ignore start-event-id end-event-id))
  (progn
    (with-open-file (str "dispatch-test-events.txt"
      :if-exists :append
      :direction :output
      :if-does-not-exist :create)
      (format str "hit noop start: ~A \\ end: ~A~%" start-event-id end-event-id))
    ;;(break "recevied event")
    (cons "bash" (list "-c" ":"))))

(defun in-bounds? (num lower upper)
  (and (>= num lower)
       (<= num upper)))


(fiveam:def-suite :kirk-v2-tests/rh-kirk-dispatch :in :kirk-v2)

(fiveam:in-suite :kirk-v2-tests/rh-kirk-dispatch)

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
  (let* ((rmpl:*environment* (rmpl:make-environment))
        (clock (mtk-executive:make-clock :simulated-clock))
         (start-timestamp (mtk-executive:clock-timestamp clock))
         (target-file (format nil "test/causal-link-mission.json"))
         (history (make-hash-table :test 'equal)))


    ;;(is-true nil "test ran")
    ;;(rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/test-random-resource.rmpl"))
    ;;(rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/two-robot-square.rmpl"))
    ;;(rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/rmpl-problem-2.rmpl"))
    ;;(rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/jpl-endurance-no-bat.rmpl"))
    ;;(rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/control_program.rmpl"))
    ;;(rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/morning-lecture/script.rmpl"))
    ;;(rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/bench_resource_IROS/control_program.rmpl"))
    (rmpl:load-rmpl (asdf:system-relative-pathname :kirk-v2 "examples/icaps-scenario.rmpl"))
    (flet (
            (log-event-execution (&key start-event-id end-event-id)
                                 (declare (ignore start-event-id end-event-id))
                                 (progn
                                   (with-open-file (str "dispatch-test-events.txt"
                                                        :if-exists :append
                                                        :direction :output
                                                        :if-does-not-exist :create)
                                     (format str "~A start: ~A \\ end: ~A~%" (mtk-executive:clock-timestamp clock) start-event-id end-event-id))
                                   ;;(break "recevied event")
                                   (cons "bash" (list "-c" ":")))))
           (flet (
            (kirk-callback (context message)
             (declare (ignore context))
             (let* ((event-timestamp (mtk-executive:time-of message)))

               (when (and (typep message 'mtk-executive:event-executed-message)
                          (rmpl/utils/is-rmpl-event-p:is-rmpl-event-p (mtk-executive:event-name-of message)))
                 (setf (gethash (mtk-executive:event-name-of message) history) event-timestamp)))))

    ;;(is-true (find-symbol (string :test-model) (rmpl/package:find-package :glider)) "could not find model")
    (let* (
           (child-executive (make-instance 'mtk-executive:echo-executive))
           ;;(child-executive (make-instance 'subprocess-executive :command #'log-event-execution))
           ;;(p (print (rmpl/package:find-package :glider)))
           (magellan (make-instance 'magellan-executive::magellan-executive))
           (kirk (make-instance 'kirk-v2:kirk-executive
                                :child-executive child-executive
                                :clock clock
                                :tolerance 5
                                :dynamic-p t
                                :verbose t
                                :simulate-p t))

           (kirk-init (make-instance 'mtk-executive:rmpl-initial-state
                                     :env rmpl:*environment*
                                     :initial-state (find-symbol (string :start-state)
                                                                 (rmpl/package:find-package :cogrob))))


           (init-ht (rmpl/initial-states::initial-state-objects-ht
                     (rmpl:get-initial-state (mtk-executive::initial-state-of kirk-init))))
           (empty-print (print init-ht))
           ;;(empty (break "pre-glider"))
           ;;(glider-1 (gethash 'glider-1 init-ht));;'simple-auv-magellan::glider init-ht))
           ;;(glider-2 (gethash 'glider-2 init-ht))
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
                          kirk kirk-model kirk-goal kirk-init #'kirk-callback))
           (kirk-planner (mtk-executive:simple-executive-make-planner kirk kirk-context))
           ;;First is for Marlyse integration
           ;;(uri "http://128.30.27.166:5000/execution/start")
           ;;(uri "http://18.30.149.211:5000/execution/start")
           ;;(empty-break (break "check context"))
           ;;(uri "http://128.30.25.175:5000/execution/start")
           ;;Internal magellan URI
           ;;(uri "http://128.31.37.201:5000/execution/plan")
           ;;(uri "http://128.31.37.94:5000/execution/start")
           (uri "http://127.0.0.1:9000/plans")
           ;;Ian Integration URI
           ;;(uri "http://128.30.9.139:9000/plans")
           (file-path (rmpl:model-file-path (rmpl:get-model (mtk-executive::rmpl-model-of kirk-model))))
           (magellan-context (mtk-executive:make-execution-context magellan file-path kirk-goal json-ver
                                                                   (lambda (context event) (print event))))

           (magellan-dispatcher (mtk-executive:simple-executive-make-dispatcher magellan magellan-context))
           (magellan-bridge-fn (lambda (qsp)
                                 (mtk-executive:execute-plan! magellan-dispatcher qsp :endpoint
                                                              uri)))
           ;;(empty-set (setf (kirk-v2/planner::planner-model-modification-preamble kirk-planner) magellan-bridge-fn))
           ;;(empty-set (setf (kirk-v2/planner::planner-context-id kirk-planner) ""))
           ;;(kirk-plan (mtk-executive:simple-executive-planner-next-plans kirk-planner))
           ;;(empty (setf (kirk-v2/planner::planner-goal-state-plan kirk-planner) (make-contingent-state-plan "target-plan")))
           (kirk-plan (time (mtk-executive:simple-executive-planner-next-plans kirk-planner)));; :callback-preamble magellan-bridge-fn)))
           (json-out (odo:serialize-to-file (first kirk-plan) (asdf:system-relative-pathname :kirk-v2 "test/iros-plan-vis.json")))

           (empty (tn:dot-visualize
                   (rmpl/state-plan/state-plan::state-plan-to-stnu

                    (first kirk-plan))
    ;;(rmpl/state-plan/state-plan::simplify-state-plan (odo:copy state-plan)))
                   (format nil "../home/lisp/common-lisp/enterprise/kirk-v2/test/final-out.pdf")
                   :format :pdf))
           ;;(kirk-plan (make-contingent-state-plan "target-plan"))


           (child-dispatcher (mtk-executive:simple-executive-make-dispatcher child-executive kirk-context))
           (empty-check (break "look at state plan"))
           (kirk-dispatcher (mtk-executive:simple-executive-make-dispatcher kirk kirk-context))
           (acceptor (make-instance 'mtk-executive-hunchentoot:executive-acceptor
                                    :executive kirk
                                    :prefix "/"
                                    :port 8888))
           ;;(context-id (mtk-executive-hunchentoot::make-hunchentoot-context-from-exec-context acceptor kirk-context))

           ;;(json-ver (get-json-exo-plan kirk-init kirk-plan))
           (empty-3 (print "made planner"))
           ;;(empty-con (print context-id))

           (empty-2 (print "made context"))
           )

      ;;(odo:serialize-to-file (first kirk-plan) (asdf:system-relative-pathname :kirk-v2 target-file))
      ;;(print kirk-plan))))
           ;;(empty-plan (remove-kirk-produces kirk-plan))
           ;;(goal-string (if (stringp kirk-plan) kirk-plan (odo:serialize-to-string kirk-plan)))
           ;;(goal-backquoted (cl-ppcre:regex-replace-all "\"" goal-string "\\\"")))
      ;;(remove-kirk-produces kirk-plan)
      ;;(is-true (string= "{\"auv\": [0, 1]}" json-ver))
      ;;(print (odo:type kirk-plan))

        ;;(break "finished planning")))))
     ;; (print kirk-plan))))
      ;;IMPORTANT NOTE; the below URI is hardcoded right now. Do make sure to change this to match the URI that magellan is running from, which must be publicly available

      ;;(with-slots (mtk-executive::planner) kirk-context
      ;;  (setf (mtk-executive::planner-preamble-of kirk-context) magellan-bridge-fn)
      ;;  (setf (kirk-v2/planner::planner-context-id mtk-executive::planner) context-id)
      ;;  (setf (kirk-v2/planner::planner-model-modification-preamble mtk-executive::planner) magellan-bridge-fn)

        ;;(hunchentoot:start acceptor)
        ;;(mtk-executive:join-context kirk-context)
      ;;(print (mtk-executive:execute-plan! magellan-dispatcher kirk-plan :endpoint "http://128.30.25.167:5000/execution/start")))))

      ;;(print json-ver)
      ;;(is-true (string= "{COORDS: [0, 1]}" json-ver))
      ;;(mtk-executive:execute-plan! kirk-dispatcher (list kirk-plan))
      ;;(mtk-executive:execute-plan! kirk-context kirk-plan)
      ;;(sleep 5)
      ;;(break "check history")
      ;;(print "end")

      )))))
      ;;(print (rmpl:model-file-path (rmpl:get-model (mtk-executive:model-of kirk-model)))))))
      ;;(print "plan below:")
      ;;(print kirk-plan)
      ;;(print "plan above")
    ;;(print (rmpl:model-file-path (rmpl:get-model (find-symbol (string :test-model) (rmpl/package:find-package :morning-lecture)))))

      ;;(mtk-executive:execute-plan! kirk-context kirk-plan))))

;;(defun remove-kirk-produces (state-plan)
;;  (dolist (event (odo:event-list state-plan))
;;    (setf (odo:annotation event ':kirk/produces) 1)))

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
(defun make-variable-state-plan (state-plan-name)
  "Example CPS state-plan adapted from the examples in the Odo repo. Describes two rovers"
  (let* ((start-event (odo:make-event :value 0 :name 'start)))
    (aprog1 (odo:make-state-plan :name state-plan-name
                                 :start-event start-event)
      (let* ((ep1-start-event (odo:make-event :name 'ep1-start))

             (ep1-end-event (odo:make-event :name 'ep1-end :uncontrollable-p t))

             (ep2-start-event (odo:make-event :name 'ep2-start))

             (ep2-end-event (odo:make-event :name 'ep2-end))

             (rover-location (odo:make-state-variable '((member "free-space" "region-a" "region-b"))
                                                      :name 'rover-location))
             (rover-x (odo:make-state-variable '(real) :name 'rover-x))
             (rover-y (odo:make-state-variable '(real) :name 'rover-y))

             (ep1 (odo:make-episode :start-event ep1-start-event
                                    :end-event ep1-end-event
                                    :contingent-p t
                                    :temporal-constraint (odo:simple-temporal ep1-start-event
                                                                              ep1-end-event
                                                                              :lower-bound 1
                                                                              :upper-bound 2
                                                                              :min-observation-delay 0
                                                                              :max-observation-delay 1)
                                    :over-all-constraints
                                    (list (odo:make-state-constraint
                                           (odo:equal (odo:@ rover-location odo:+current-time+) "region-a")))
                                    :name 'ep1))
             (ep2 (odo:make-episode :start-event ep2-start-event
                                    :end-event ep2-end-event
                                    :temporal-constraint (odo:simple-temporal ep2-start-event
                                                                              ep2-end-event
                                                                              :lower-bound 1
                                                                              :upper-bound 2)
                                    :over-all-constraints
                                    (list (odo:make-state-constraint
                                           (odo:equal (odo:@ rover-location odo:+current-time+) "region-b")))
                                    :name 'ep2))

             (tc1 (odo:make-constraint (odo:simple-temporal start-event
                                                            ep1-start-event
                                                            :upper-bound 1)
                                       :name 'start-ep1-bound))
             (tc2 (odo:make-constraint (odo:simple-temporal ep1-end-event
                                                            ep2-start-event
                                                            :lower-bound 0
                                                            :upper-bound 1)
                                       :name 'episode-downtime-bound))
             (tc3 (odo:make-constraint (odo:simple-temporal start-event
                                                            ep2-end-event
                                                            :lower-bound 5)
                                       :name 'overall-time-bound)))

        ;; Add the other variables
        (odo:state-space-add! it rover-location)

        (odo:state-space-add! it rover-x)
        (odo:state-space-add! it rover-y)

        (odo:add-goal-episode! it ep1 ep2)
        (odo:add-constraint! it tc1)
        (odo:add-constraint! it tc2)
        (odo:add-constraint! it tc3)))))
