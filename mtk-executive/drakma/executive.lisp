(in-package #:mtk-executive-drakma)

(exec:define-executive-class drakma-executive-client ()
  ((base-url
    :type string
    :initarg :base-url
    :reader base-url-of)
   (name
    :reader name-of)))

(defun uri-for (executive resource)
  (puri:merge-uris resource (base-url-of executive)))

(defun http-request (uri &key (method :get))
  (multiple-value-bind (body status headers)
      (let ((drakma:*text-content-types*
              (list* (cons "application" "json") drakma:*text-content-types*)))
        (drakma:http-request uri :method method))
    (let ((content-type (drakma:header-value :content-type headers)))
      (unless (equal content-type "application/json")
        (error "Unknown response type from executive"))
      (setf body (jsown:parse body))
      (unless (= 200 status)
        (error "Error from executive: ~A" (jsown:val body "message")))
      body)))

(defun cache-metadata (executive)
  (let ((obj (http-request (uri-for executive "metadata"))))
    (setf (slot-value executive 'name) (jsown:val obj "name"))))

(defmethod slot-unbound (class (executive drakma-executive-client) (slot-name (eql 'name)))
  (cache-metadata executive)
  (name-of executive))

(defmethod exec:executive-name ((executive drakma-executive-client))
  (name-of executive))
