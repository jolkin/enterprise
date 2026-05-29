;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)

;;; ***********************************************************************
;;;
;;;                FIFO Queue
;;;
;;; ***********************************************************************

;;; Implements a First In First Out Queue object.

(defclass queue ()

  ((first
    :accessor queue-first
    :initform nil
    :documentation "Points to the list of queue entries, in order to be ~
                    dequeued.")
   (last
    :accessor queue-last
    :initform nil
    :documentation "Points to the last entry on the queue")))

(defgeneric clear-queue! (Q)
  (:documentation
   "Removes all entries from fifo queue Q."))

(defmethod clear-queue! ((Q queue))

  "Removes all entries from fifo queue Q."

  (setf (queue-first Q) nil)
  (setf (queue-last Q) nil))

(defgeneric queue-empty? (Q)
  (:documentation
   "Returns True iff Q contains no entries."))

(defmethod queue-empty? ((Q queue))

  "Returns True iff Q contains no entries."

  (null (queue-first Q)))

(defgeneric queue-elements (Q)
  (:documentation
   "Returns a list of the elements on the queue.
    List MUST NOT be destructively modified."))

(defmethod queue-elements ((Q queue))

  "Returns a list of the elements on the queue.
   List MUST NOT be destructively modified."

  (queue-first Q))

(defgeneric queue-insert! (item Q)
  (:documentation
   "Inserts ITEM onto first-in first-out queue Q."))

(defmethod queue-insert! (item (Q queue))

  "Inserts ITEM onto first-in first-out queue Q."

  (let ((item-list (list item)))

    (cond ((null (queue-first Q))

           (setf (queue-first Q) item-list)
           (setf (queue-last Q) item-list))

          (:otherwise

           (setf (rest (queue-last Q)) item-list)
           (setf (queue-last Q) item-list)))))

(defgeneric queue-pop (Q)
  (:documentation
   "Removes and returns the next item on first-in first-out queue Q.
    Entries are returned in the order added."))

(defmethod queue-pop ((Q queue))

  "Removes and returns the next item on first-in first-out queue Q.
   Entries are returned in the order added."

  (when (eql (queue-first Q)
             (queue-last Q))

    (setf (queue-last Q) nil))

  (pop (queue-first Q)))

(defgeneric queue-contains (item Q)
  (:documentation
   "Returns T if the queue contains the item, otherwise NIL."))

;;; check whether a queue contains an item
(defmethod queue-contains (item (Q queue))

  "Returns T if the queue contains the item, otherwise NIL."

  (dolist (i (queue-first Q))

    (when (eql item i)

      (return T))))
