(in-package #:mtk-executive-hunchentoot)

(defun jsonify (obj &key (code toot:+http-ok+))
  "Given a JSOWN object, set the response content-type to application/json, the
return code to CODE, and return the string representation of OBJ."
  (setf (toot:content-type*) "application/json"
        (toot:return-code*) code)
  (jsown:to-json obj))

(defun unjsonify ()
  "Return a JSOWN object, decoded from the active request's body. Aborts the
request with a 400 if the content type is not application/json."
  (unless (equal "application/json" (toot:header-in* :content-type))
    (toot:abort-request-handler
     (jsonify (jsown:new-js
                ("message" "Incorrect content type"))
              :code toot:+http-bad-request+)))
  (let* ((raw-data (toot:raw-post-data :force-text t)))
    ;;(break raw-data)
    (jsown:parse raw-data)))

(defun get-data-str ()
   "Return the raw string from the post data (useful for using odo decoder later)."
  (unless (equal "application/json" (toot:header-in* :content-type))
    (toot:abort-request-handler
     (jsonify (jsown:new-js
                ("message" "Incorrect content type"))
              :code toot:+http-bad-request+)))
  (let* ((raw-data (toot:raw-post-data :force-text t)))
    raw-data))
