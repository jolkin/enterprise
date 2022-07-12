(in-package #:mtk-executive-mcclim/clim-executive)

(clim:define-application-frame clim-echo-executive-app ()
  ((lock
    :initform (clim-sys:make-lock)))
  (:panes
   (app :application
        :display-function nil
        :height 400
        :width 600)))

(exec:define-executive-class clim-executive (exec:echo-executive)
  (frame)
  (:goal-types exec:state-plan-goal)
  (:default-initargs
   :name "clim"))

(defmethod initialize-instance :after ((executive clim-executive) &key)
  (setf (slot-value executive 'frame)
        (clim:find-application-frame (format nil "CLIM Executive ~A" (exec:executive-name executive))
                                     :frame-class 'clim-echo-executive-app :own-process t)))

(defclass clim-dispatcher ()
  ((executive
    :initarg :executive
    :reader exec:executive-of)
   (context
    :initarg :context)))

(defmethod exec:simple-executive-make-dispatcher ((executive clim-executive) context)
  (make-instance 'clim-dispatcher
                 :executive executive
                 :context context))

(defmethod exec:send-message ((dispatcher clim-dispatcher) message)
  (exec:send-message (slot-value dispatcher 'context) message))

(defmethod exec:execute-plan! ((dispatcher clim-dispatcher) plan &key)
  (let* ((executive (exec:executive-of dispatcher))
         (frame (slot-value executive 'frame)))
    (clim-sys:with-lock-held ((slot-value frame 'lock))
      (let ((stamp (exec:clock-timestamp (exec:clock-of executive)))
            (event-name (odo:event-name (odo:state-plan-start-event plan))))
        (exec:send-message dispatcher (make-instance 'exec:event-executed-message
                                                     :time stamp
                                                     :event-name event-name))
        (format (clim:find-pane-named frame 'app) "~A: ~A~%"
                stamp
                event-name)))))
