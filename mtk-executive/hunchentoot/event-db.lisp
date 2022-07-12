(in-package #:mtk-executive-hunchentoot)

(defclass message-db ()
  ((all-messages
    :initform (make-array 50 :fill-pointer 0 :adjustable t)
    :reader all-messages-of)
   (lock
    :initform (bt:make-lock)
    :reader lock-of)
   (mailboxes
    :initform ()
    :accessor mailboxes-of))
  (:documentation
   "An in-memory database of messages produced by an execution context."))

(defun add-message (db message)
  "Add a message to the database and notify all listeners."
  (let (mailboxes)
    (bt:with-lock-held ((lock-of db))
      (vector-push-extend message (all-messages-of db))
      (setf mailboxes (mailboxes-of db)))
    (dolist (box mailboxes)
      (safe-queue:mailbox-send-message box message))))

(defun get-new-mailbox (db &optional (last-index 0))
  "Get a new mailbox that will have each message (including subsequent ones)
sent to it."
  (bt:with-lock-held ((lock-of db))
    (let ((box (safe-queue:make-mailbox
                :initial-contents (subseq (all-messages-of db) last-index))))
      (push box (mailboxes-of db))
      box)))

(defun remove-mailbox (db box)
  "Remove a mailbox from the database and no longer send messages to it."
  (bt:with-lock-held ((lock-of db))
    (setf (mailboxes-of db) (remove box (mailboxes-of db)))))
