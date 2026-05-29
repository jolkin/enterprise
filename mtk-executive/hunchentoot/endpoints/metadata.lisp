(in-package #:mtk-executive-hunchentoot)

(defun metadata (executive)
  (jsonify (jsown:new-js
             ("name" (exec:executive-name executive)))))
