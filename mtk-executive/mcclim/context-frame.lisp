(in-package #:mtk-executive-mcclim/context-frame)

(clim:define-application-frame context-frame ()
  ((context
    :initarg :context)
   (lock
    :initform (bt:make-lock))
   (msgs
    :initform nil)
   (plans
    :initform nil)
   (detail-object
    :initform nil))
  (:pointer-documentation t)
  (:panes
   (summary :application
            :display-function 'display-context-summary-frame
            :height 400
            :width 400)
   (detail :application
           :display-function 'display-context-detail-frame
           :height 400
           :width 900
           :default-view (make-instance 'odo+mcclim:graphical-view))
   (detail-2 :application
             :display-function 'display-context-detail-frame
             :height 400
             :width 600
             :default-view (make-instance 'odo+mcclim:detailed-view))
   (int :interactor
        :height 200
        :width 1300))
  (:layouts
   (default (clim:vertically ()
              (clim:horizontally () summary detail detail-2)
              int))))

(defun make-context-and-frame (executive goal)
  (let* ((context-frame (clim:make-application-frame 'context-frame))
         (context
           (exec:make-execution-context executive goal nil
                                        (make-handle-context-callback context-frame))))
    (setf (slot-value context-frame 'context) context)
    (values context context-frame)))

(defclass new-msg-event (clim:event)
  ((sheet
    :initarg :sheet
    :reader clim:event-sheet)))

(defmethod clim:handle-event (client (event new-msg-event))
  (clim:with-application-frame (frame)
    (clim:redisplay-frame-pane frame client)))

(defun context-frame-callback (frame msg)
  (bt:with-lock-held ((slot-value frame 'lock))
    (push msg (slot-value frame 'msgs))
    (when (typep msg 'exec:plan-found-message)
      (push (exec:plan-found-message-plan msg) (slot-value frame 'plans)))
    (clim:queue-event (clim:frame-top-level-sheet frame)
                      (make-instance 'new-msg-event
                                     :sheet (clim:find-pane-named frame 'summary)))))

(defun make-handle-context-callback (context-frame)
  (lambda (context msg)
    (declare (ignore context))
    (context-frame-callback context-frame msg)))

(clim:define-presentation-method clim:present (message
                                               (type exec:execution-context-message)
                                               stream
                                               view
                                               &key)
  (format stream "~A~%" message))

(defun display-context-summary-frame (frame pane)
  (format pane "Planning state: ~A~%" (exec:planning-state-of
                                       (slot-value frame 'context)))
  (format pane "Plans: ~%")
  (dolist (plan (reverse (slot-value frame 'plans)))
    (clim:present plan 'odo:odo-state-plan :stream pane)
    (terpri pane))
  (format pane "Messages: ~%")
  (dolist (msg (reverse (slot-value frame 'msgs)))
    (clim:present msg 'exec:execution-context-message :stream pane)
    (terpri pane)))

(clim:define-presentation-to-command-translator detailed-view
    (odo:odo-object com-inspect context-frame)
    (object)
  (list object))

(define-context-frame-command (com-start-planning :name t) ()
  (exec:start-planning! (slot-value clim:*application-frame* 'context)))

(define-context-frame-command (com-start-executing :name t) ((plan 'odo:odo-state-plan))
  (clim:with-application-frame (frame)
    (exec:execute-plan! (slot-value frame 'context) plan)))

(define-context-frame-command (com-inspect :name t) ((object 'odo:odo-object))
  (clim:with-application-frame (frame)
    (setf (slot-value frame 'detail-object) object)))

(defun display-context-detail-frame (frame pane)
  (let ((object (slot-value frame 'detail-object)))
    (unless (null object)
      (clim:present object (class-name (class-of (odo:odo-type object))) :stream pane)
      ;; Workaround for display bug with graphs wrapped in presentations. See:
      ;; <https://irclog.tymoon.eu/libera/%23clim?around=1636649414#1636649414>.
      (clim:stream-replay pane))))
