(in-package #:mtk-utils-threading-test)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; THREAD TEST

(defparameter *mailbox* (make-mailbox))
(defvar *stop-mailbox* (make-mailbox))

(defun send-stop ()
  (mailbox-send *stop-mailbox* :stop))

(defun read-stop ()
  (eq (mailbox-peek *stop-mailbox*) :stop))

(defun clear-stop ()
  (threads:synchronized-on
   *stop-mailbox*
   (setf (mailbox-queue *stop-mailbox*) '())))

(defun tfn1 ()
  (loop
     (when (read-stop)
       (return))
     (mailbox-send *mailbox* (format nil "thread1"))
     (sleep 1)))

(defun tfn2 ()
  (loop
     (when (read-stop)
       (return))
     (mailbox-send *mailbox* (format nil "thread2"))
     (sleep 1)))

(defun tprint-mailbox ()
  (loop
     (when (read-stop)
       (return))
     (format t "~s~%" (mailbox-read *mailbox*))))

(defparameter *thread1* (bordeaux-threads:make-thread #'tfn1))
(defparameter *thread2* (bordeaux-threads:make-thread #'tfn2))
(defparameter *thread3* (bordeaux-threads:make-thread #'tprint-mailbox))
