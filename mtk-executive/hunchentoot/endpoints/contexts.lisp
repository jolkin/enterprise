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

(defun make-context-callback (ht-context)
  "Make a callback function that can be used by the wrapped context to report
messages. The returned function simply adds the messages to the
HUNCHENTOOT-CONTEXT's MESSAGE-DB."
  (lambda (context message)
    (declare (ignore context))
    (when (typep message 'exec:plan-found-message)
      (setf message (make-instance 'toot-plan-found-message
                                   :id (add-plan ht-context (exec:plan-found-message-plan message))
                                   :plan (exec:plan-found-message-plan message))))
    (add-message (message-db-of ht-context) message)
    (when (typep message 'exec:context-finished-message)
      ;; Tell all the consumers that we're done.
      (add-message (message-db-of ht-context) nil))))

(defun make-context (acceptor)
  "Create a new context, using the data from the POST."
  (let ((data (unjsonify))
        (executive (executive-of acceptor))
        (ht-context (make-instance 'hunchentoot-context)))
    (setf (context-of ht-context)
          (exec:make-execution-context executive nil (parse-goal (jsown:val data "goal")) nil
                                       (make-context-callback ht-context)))
    (bt:with-lock-held ((lock-of acceptor))
      (setf (gethash (id-of ht-context) (context-ht-of acceptor))
            ht-context))
    (jsonify (jsown:new-js
               ("contextId" (id-of ht-context))))))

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
     (jsonify (jsown:new-js
                ("state" (str:camel-case (string (exec:planning-state-of context)))))))
    ((and (eql method :put)
          (equal resource "/planner/start"))
     (exec:start-planning! context))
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
           (setf plan (odo:internalize (jsown:val data "plan") :format :jsown))
           (setf plan (get-plan context id)))
       (exec:execute-plan! context plan)))
    ;; an exogenous event occurred that the executive needs to know about (eg. for dynamic
    ;; scheduling)
    ((and (eql method :post)
          (equal resource "/execution/event"))
     (let* ((data (unjsonify)))
       (exec:receive-event! data)))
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
