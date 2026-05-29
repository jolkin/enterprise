;;; -*- Mode:Common-Lisp; Package:cl-user; Base:10 -*-

;;; Copyright (c) 1999 - 2012 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

;;; Authors:
;;;   David Wang

(in-package #:make-dependency-diagram)

(defun all-system-dependencies-to-file (system-name outfile)
  "Outputs the systems that SYSTEM-NAME depends on in CSV format to OUTFILE.
   The directory structure leading to OUTFILE must exist, otherwise
   OUTFILE will not be created."
  (with-open-file (stream outfile
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (all-system-dependencies-to-stream system-name stream)))

(defun all-system-dependencies-to-stream (system-name &optional (stream t))
  "Prints to STREAM all the systems that SYSTEM-NAME depends on.
   In particular, it outputs in CSV format, where each row in the CSV
   represents a system and the systems it depends on.
   The first entry in each row is the child-system.
   The remaining entries are the parent-systems it depends on."
  (loop for system-deps in (get-all-system-dependencies system-name) do
       (loop for system in system-deps do
            (format stream "~a," (asdf:component-name system)))
       (format stream "~%"))
  (format stream "~%"))
