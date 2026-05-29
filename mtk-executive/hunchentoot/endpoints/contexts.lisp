(in-package #:mtk-executive-hunchentoot)

(defun jsown-to-initarg-list (jsown)
  "Given a jsown object, create a plist of initargs for MAKE-INSTANCE."
  (let ((plist ()))
    (jsown:do-json-keys (key val) jsown
      (push val plist)
      (push (alex:make-keyword (uiop:standard-case-symbol-name (str:param-case key)))
            plist))
    plist))

(defun parse-goal (data)
  "Given a jsown object representing a goal (two fields: type and initargs),
instantiate a goal."
  (let* ((type (jsown:val data "type"))
         (class-name (exec:goal-class-name-for-json-name type))
         (initargs (jsown-to-initarg-list (jsown:val-safe data "initargs"))))
    (apply #'make-instance class-name initargs)))

(defun parse-goal-odo (data)
  ;;(alexandria:when-let ((out (break "alex check")))
  ;;  (format t "hit"))
  (odo/io/jsown::internalize-object (make-instance 'odo/io/jsown::jsown-decoder) :jsown (jsown:parse data) nil))

(defun make-context-callback (ht-context executive)
  "Make a callback function that can be used by the wrapped context to report
messages. The returned function simply adds the messages to the
HUNCHENTOOT-CONTEXT's MESSAGE-DB."
  (let* ((start-timestamp))
    (lambda (context message)
      (declare (ignore context))
      (when (typep message 'mtk-executive:execution-started-message)
        (setf start-timestamp (mtk-executive:clock-timestamp (mtk-executive:clock-of executive))))
      
      (let* ((event-name (cond ((typep message 'mtk-executive:execution-started-message)
                                "+Start-Execution+")
                               ((typep message 'mtk-executive:event-executed-message)
                                (mtk-executive:event-name-of message))
                               ((typep message 'mtk-executive:execution-finished-message)
                                "+End-Execution+")))
             (event-timestamp (mtk-executive:time-of message))
             (elapsed-time (mtk-executive:seconds-elapsed start-timestamp event-timestamp))
             (event-time elapsed-time))
        
        
        (cl-ansi-text:with-color (:green :effect :bright)
          (format t "Confirmed execution: ~A at t=~A~%" event-name event-time))
        
        ;; this is what actually kills execution and all the threads that are created below
        )
      
      (when (typep message 'exec:plan-found-message)
        (setf message (make-instance 'toot-plan-found-message
                                     :id (add-plan ht-context (exec:plan-found-message-plan message))
                                     :time (local-time:universal-to-timestamp (get-universal-time))
                                     :plan (exec:plan-found-message-plan message))))
      (add-message (message-db-of ht-context) message)
      (when (typep message 'exec:context-finished-message)
        ;; Tell all the consumers that we're done.
        (add-message (message-db-of ht-context) nil)))))

(defun make-context (acceptor)
  "Create a new context, using the data from the POST."
  (let ((data (get-data-str))
        (executive (executive-of acceptor))
        (ht-context (make-instance 'hunchentoot-context)))
    ;;(format t "making new context")
    ;;(force-output)
    ;;(break "hit break")
    (setf (context-of ht-context)
          (exec:make-execution-context executive nil (parse-goal-odo data) nil
                                       (make-context-callback ht-context executive)))
    ;;(break "hit break")
    ;;(force-output)
    (bt:with-lock-held ((lock-of acceptor))
      (setf (gethash (id-of ht-context) (context-ht-of acceptor))
            ht-context))
    (format t "new context ~A" (id-of ht-context))
    (jsonify (jsown:new-js
               ("contextId" (id-of ht-context))))))

(defun make-hunchentoot-context-from-exec-context (acceptor context)
  (let* ((ht-context (make-instance 'hunchentoot-context)))
    (setf (context-of ht-context) context)
    (bt:with-lock-held ((lock-of acceptor))
      (setf (gethash (id-of ht-context) (context-ht-of acceptor))
            ht-context))
    (id-of ht-context)))
      

(defun context-event-handler (acceptor context)
  "Stream messages back to the client using SSE."
  (declare (ignore acceptor))
  (setf (toot:content-type*) "text/event-stream")
  (let* ((stream (flex:make-flexi-stream (toot:send-headers) :external-format :utf-8))
         (last-seen-event (toot:header-in* :last-event-id))
         (event-id (if (null last-seen-event)
                       0
                       (1+ last-seen-event)))
         (mailbox (get-new-mailbox (message-db-of context) event-id)))
    (unwind-protect
         (loop
           (multiple-value-bind (message exists-p)
               (safe-queue:mailbox-receive-message mailbox :timeout 15)
             (cond
               ((and exists-p
                     (null message))
                ;; We're done!
                (return))
               (exists-p
                (format stream "data: ")
                (write-string (jsown:to-json (encode-message-to-jsown message)) stream)
                (format stream "~C" #\Linefeed)
                ;; Send the message ID
                (format stream "id: ~D~C~C" event-id #\Linefeed #\Linefeed)
                (incf event-id))
               (t
                ;; Keep the connection alive.
                (format stream ": ping~C" #\Linefeed)))))
      (remove-mailbox (message-db-of context) mailbox)
      (close stream))))

(defun handle-context-resource (acceptor method context resource)
  "Dispatch on contexts."
  (cond
    ((and (eql method :delete)
          (or (equal resource "")
              (equal resource "/")))
     (exec:destroy-context! context))
    ((and (eql method :get)
          (equal resource "/events"))
     (context-event-handler acceptor context))
    ((and (eql method :get)
          (equal resource "/planner/state"))
     (break (str:camel-case (string (exec:planning-state-of (context-of context)))))
     (jsonify (jsown:new-js
                ("state" (str:camel-case (string (exec:planning-state-of (context-of context))))))))
    ((and (eql method :put)
          (equal resource "/planner/start"))
     (exec:start-planning! (context-of context)))
    ((and (eql method :put)
          (equal resource "/planner/stop"))
     (exec:stop-planning! context))
    ((and (eql method :put)
          (equal resource "/planner/resume"))
     (exec:resume-planning! context))
    ((and (eql method :put)
          (equal resource "/planner/pause"))
     (exec:pause-planning! context))
    ((and (eql method :post)
          (equal resource "/execution/start"))
     (let* ((data (unjsonify))
            plan
            (id (jsown:val-safe data "id")))
       (if (null id)
           (setf plan (odo/io/jsown::internalize-object (make-instance 'odo/io/jsown::jsown-decoder) :jsown data nil))
           (setf plan (get-plan context id)))
       (exec:execute-plan! (context-of context) (list plan))))
    ;; an exogenous event occurred that the executive needs to know about (eg. for dynamic
    ;; scheduling)
    ((and (eql method :post)
          (equal resource "/execution/event"))
     ;;(break "decoding event")
     (let* ((data (unjsonify)))
       ;;(break "received event!")
       (exec:receive-event! (context-of context) data nil)))
    (t
     (jsonify (jsown:new-js
                ("message" (format nil "unknown resource ~S for request" resource)))
              :code toot:+http-bad-request+))))

(defun split-context-path (path)
  (values-list
   (coerce
    (nth-value
     1
     (cl-ppcre:scan-to-strings
      '(:sequence
        :start-anchor
        "/contexts/"
        (:register (:greedy-repetition 0 nil (:inverted-char-class #\/)))
        (:register
         (:alternation
          :void
          (:sequence "/" (:greedy-repetition 0 nil :everything))))
        :end-anchor)
      path))
    'list)))

(defun contexts-handler (acceptor method path)
  (if (and (eql method :post)
           (equal path "/contexts"))
      (make-context acceptor)
      (multiple-value-bind (id resource)
          (split-context-path path)
        (let ((context (get-context acceptor id)))
          (if (null context)
              (jsonify (jsown:new-js
                         ("message" "no such context"))
                       :code toot:+http-not-found+)
              (handle-context-resource acceptor method context resource))))))
