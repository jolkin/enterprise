(in-package #:mtk-executive-hunchentoot)

(defclass toot-plan-found-message (exec:plan-found-message)
  ((id
    :initarg :id
    :reader id-of))
  (:documentation
   "An message representing that a plan has been found."))

(defgeneric encode-message-to-jsown (message))

(defgeneric encode-field (field))

(defmethod encode-field ((field string))
  field)

(defmethod encode-field ((field number))
  field)

(defmethod encode-field ((field (eql t)))
  t)

(defmethod encode-field ((field list))
  (mapcar #'encode-field field))

(defmethod encode-field ((field vector))
  (map 'list #'encode-field field))

(defmethod encode-field ((field local-time:timestamp))
  (with-output-to-string (s)
    (local-time:format-timestring s field)))

(defmethod encode-field (field)
  (if (odo:odo-type-p field 'odo:odo-object)
      (odo:externalize field :format :jsown)
      (error "Unable to encode ~S in JSOWN" field)))

(defmethod encode-message-to-jsown ((message exec:execution-context-message))
  (let* ((class (class-of message))
         (slots (c2mop:class-slots class))
         (out (jsown:empty-object)))
    (dolist (slot slots)
      (let ((initargs (c2mop:slot-definition-initargs slot)))
        (unless (null initargs)
          (setf (jsown:val out (str:camel-case (string (first initargs))))
                (encode-field (slot-value message (c2mop:slot-definition-name slot)))))))))

(defmethod encode-message-to-jsown ((message toot-plan-found-message))
  (jsown:new-js
    ("time" (with-output-to-string (s)
              (local-time:format-timestring s (exec:time-of message))))
    ("id" (id-of message))))
