(in-package #:mtk-executive-hunchentoot)

(defclass executive-acceptor (toot:acceptor)
  ((prefix
    :reader prefix-of
    :initform "/"
    :initarg :prefix
    :documentation
    "A string naming the prefix of the request's SCRIPT-NAME where the
executive API should be exposed. Must end in a #\\/.")
   (lock
    :initform (bt:make-lock)
    :reader lock-of
    :documentation
    "The lock used to access the CONTEXT-HT.")
   (context-ht
    :initform (make-hash-table :test 'equal)
    :reader context-ht-of
    :documentation
    "A hash table mapping context IDs (strings) to instances of
HUNCHENTOOT-CONTEXT.")
   (executive
    :reader executive-of
    :initarg :executive
    :documentation
    "The wrapped executive."))
  (:documentation
   "A subclass of HUNCHENTOOT:ACCEPTOR that adds wraps an EXECUTIVE and adds
routes for the Executive API."))

(defclass hunchentoot-context (exec:execution-context)
  ((id
    :initform (write-to-string (uuid:make-v4-uuid))
    :reader id-of
    :documentation
    "The string ID of this context.")
   (context
    :initarg :context
    :accessor context-of
    :documentation
    "The wrapped context.")
   (lock
    :initform (bt:make-lock)
    :reader lock-of
    :documentation
    "The lock used to access the plan-db")
   (plan-db
    :initform (make-array 50 :fill-pointer 0 :adjustable t)
    :reader plan-db-of
    :documentation
    "The set of plans produced by this executive.")
   (message-db
    :initform (make-instance 'message-db)
    :reader message-db-of
    :documentation
    "The MESSAGE-DB containing all messages produced by this context."))
  (:documentation
   "An EXECUTION-CONTEXT for those started through the HTTP API. Wraps the
EXECUTIVE-ACCEPTOR's executive's native context object."))

(defun get-context (acceptor context-id)
  "Return the HUNCHENTOOT-CONTEXT instance associated with CONTEXT-ID."
  (bt:with-lock-held ((lock-of acceptor))
    (gethash context-id (context-ht-of acceptor))))

(defun add-plan (context plan)
  "Add a PLAN to the PLAN-DB of CONTEXT. Returns the id of the PLAN."
  (bt:with-lock-held ((lock-of context))
    (vector-push-extend plan (plan-db-of context))))

(defun get-plan (context plan-id)
  "Get the plan corresponding to PLAN-ID from the PLAN-DB of CONTEXT."
  (bt:with-lock-held ((lock-of context))
    (aref (plan-db-of context) plan-id)))

(defmethod toot:handle-request ((acceptor executive-acceptor)
                                req)
  "If the request's script-name and the ACCEPTOR's PREFIX match, handle the
request using DISPATCH-EXECUTIVE."
  (declare (ignore req))
  (if (uiop:string-prefix-p (prefix-of acceptor) (toot:script-name*))
      (dispatch-and-time-request acceptor)
      (call-next-method)))

(defmethod dispatch-and-time-request ((acceptor executive-acceptor))
  (with-slots (executive) acceptor
    (let* ((path (toot:script-name*))
           (suffix (subseq path (1- (length (prefix-of acceptor)))))
           (method (toot:request-method*))
           (req-labels (list (string method) suffix)))
      (if (exec:has-prometheus-integration-p executive)
          (prog1
            (exec:with-histogram.time executive (:name "requests_duration" :labels req-labels)
              (dispatch-executive acceptor method suffix))
            (exec:counter.inc executive :name "requests_total"
                                        :labels req-labels))
          (dispatch-executive acceptor method suffix)))))

(defun dispatch-executive (acceptor method suffix)
  "Dispatch on the executive endpoints."
  (let* ((executive (executive-of acceptor)))
    (cond
      ((and (eql method :get)
            (equal suffix "/metadata"))
       (metadata executive))
      ((and (eql method :get)
            (equal suffix "/metrics")
            (exec:has-prometheus-integration-p executive))
       ;; respond with prometheus metrics when appropriate
       (exec:generate-http-metrics executive))
      ((uiop:string-prefix-p "/contexts" suffix)
       (contexts-handler acceptor method suffix))
      (t
       (jsonify (jsown:new-js
                  ("message" (format nil "Bad request combo ~A ~A" method suffix)))
                :code toot:+http-bad-request+)))))
