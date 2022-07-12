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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;           Backup and Restoration of the Current State of an STN
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Author:
;;;   Peng Yu

;;; Style Revision:
;;;   Brian Williams

;;; To Do: BCW: Peng, please do the following:
;;; o checked - Convert to methods and classes.

;;; o checked - Provide complete and consistent documentation strings for all functions,
;;;   variables and parameters.
;;;    - Document Function performed, Inputs, Outputs, Assumptions, Side Effects.

;;; o checked - Provide consistent naming
;;;   - Imperative procedures without meaninful results should end with "!"
;;;   - Tests and Flags should end with "?".
;;;   - Underscore _ should be changed to dash -.

;;; o checked - Move to its own suitably named file, and document interface functions
;;;   at the top of the file.

;;; ***********************************************************************
;;;
;;;        STN Backup Storage
;;;
;;; ***********************************************************************

;; This class is used for temporally backing up one or part of a STN during
;; relaxation or consistency checking.

(defvar d-edge-backup nil "Matrix storing backed up input d-edge information.")


(defmethod d-edge-backup-parameters (start end ub lb removed)

  "Create the record for a single edge information."

  (list :start start :end end :ub ub :lb lb :removed removed))


(defmethod add-record (d-edge-to-backup)

  "Adds the list of single edge information to the matrix d-edge-backup."

  (push d-edge-to-backup d-edge-backup))


(defmethod where (&key start end ub)

  "A search function to locate certain edge stored in the matrix."

  #'(lambda (d-edge-to-backup)
      (and
       (if start    (equal (getf d-edge-to-backup :start)  start)  t)
       (if end   (equal (getf d-edge-to-backup :end) end) t)
       (if ub   (equal (getf d-edge-to-backup :ub) ub) t))))


(defmethod select (selector-fn)

  "Extracts the edge found by the WHERE function."

  (remove-if-not selector-fn d-edge-backup))


(defmethod delete-rows (selector-fn)

  "Remove duplicated edges in the matrix."

  (setf d-edge-backup (remove-if selector-fn d-edge-backup)))


;;;  Parameters  used to capture current edge information.

;;; Add documentation strings for all three parameters - BCW
(DEFPARAMETER lowerbound 0)
(DEFPARAMETER upperbound 0)

;;; Removed is a flag and should end with ? - BCW
(DEFPARAMETER removed nil)

(defmethod return-lb (input-db)

  "Return the lower bound of a certain edge.
   Here input-db is a temporary list which contains one edge only"

  (dolist (constraint-list input-db)

    (setf lowerbound (getf constraint-list :lb)))

  (return-from return-lb lowerbound))


(defmethod return-ub (input-db)

  "Return the upper bound of a certain edge.
   Here input-db is a temporary list which contains one edge only."

  (dolist (constraint-list input-db)

    (setf upperbound (- (getf constraint-list :ub) 1000000)))

  (return-from return-ub upperbound))

(defmethod return-removed (input-db)

  "Return the Removed? parameter of a certain edge.
   Here input-db is a temporary list which contains one edge only."

  (dolist (constraint-list input-db)

    (setf removed (getf constraint-list :removed)))

  (return-from return-removed removed))


(defmethod d-edge-print (events-in-stn)

  "Print d-edges in current STN."

  (dolist (event-printing events-in-stn)

;;; (format t "~%[Backup] event: ~a ub: ~a lb: ~a status: ~a~%"
;;;     event-printing (event-lb event-printing)
;;;     (event-ub event-printing) (event-status event-printing))

  (dolist (d-edge (event-successors event-printing))


    (when (not (d-edge-removed? d-edge))
        (format t "Edge: ~a  ub: ~a ~%"
                d-edge (d-edge-ub d-edge))))))

(defmethod d-edge-backup (events-in-stn)

  "Backup d-edges in current STN."

  (dolist (row-in-backup d-edge-backup)
    (delete-rows (where :start (getf row-in-backup :start)
            :end (getf row-in-backup :end)
            :ub (getf row-in-backup :ub))))

  (dolist (event-printing events-in-stn)

;;; (format t "~%[Backup] event: ~a ub: ~a lb: ~a status: ~a~%"
;;;     event-printing (event-lb event-printing)
;;;     (event-ub event-printing) (event-status event-printing))

    (dolist (d-edge (event-successors event-printing))

      (format t "[Edge backup] event-successors edges: ~a  ~
                removed?: ~a ub: ~a lb?: ~a  removed?: ~a~%"
              d-edge (d-edge-removed? d-edge) (d-edge-ub d-edge)
              (d-edge-lower-bound? d-edge) (d-edge-removed? d-edge))

      (when (and (not (eql (d-edge-ub d-edge) +infinity+))
                 (not (eql (d-edge-ub d-edge) +-infinity+)))
        (add-record (d-edge-backup-parameters (d-edge-start d-edge)
                                              (d-edge-end d-edge)
                                              (+ 1000000 (d-edge-ub d-edge))
                                              (d-edge-lower-bound? d-edge)
                                              (d-edge-removed? d-edge)))))))


(defmethod d-edge-recovery (events-in-stn)

  "Restore d-edges of STN to the backed up state."

  (dolist (event-printing events-in-stn)

;;; (format t "~% d-edge-backup is : ~a ~%" d-edge-backup)
;;; (format t "~% event: ~a ub: ~a lb: ~a status: ~a   ~%"
;;;     event-printing (event-lb event-printing)
;;;     (event-ub event-printing) (event-status event-printing))

    (dolist (d-edge (event-successors event-printing))

      (when (and (not (eql (d-edge-ub d-edge) +infinity+))
                 (not (eql (d-edge-ub d-edge) +-infinity+)))

        (when (> (d-edge-ub d-edge) 10000)

          (setf (d-edge-removed? d-edge)
                (return-removed (select (where :start (d-edge-start d-edge)
                                               :end (d-edge-end d-edge)
                                               :ub (d-edge-ub d-edge)))))
          (setf (d-edge-ub d-edge)
                (return-ub (select (where :start (d-edge-start d-edge)
                                          :end (d-edge-end d-edge)
                                          :ub (d-edge-ub d-edge))))))))))

;;; NOTE: The following should follow the last code block, before )))
;;; but it causes linting error
;;;   (format t "[Edge Recovered] event-successors edges: ~a ~
;;;                 removed?: ~a ub: ~a lb?: ~a  removed?: ~a~%"
;;;       d-edge (d-edge-removed? d-edge) (d-edge-ub d-edge)
;;;       (d-edge-lower-bound? d-edge) (d-edge-removed? d-edge))

;;; FIX:
;;; o BCW: I don't understand what this is doing.
;;;   It needs a clearer explanation and a careful review.
;;;   We shouldn't be approximating infinity with a large number.
;;;   This doesn't seem like a correct solution.  - Action item for Peng Yu.

;;; To Do:
;;; o This function doesn't appear to be in the correct file conceptually.
;;;   If it remains, move it.  - Action item for Peng Yu.

(defmethod d-edge-relaxation (events-in-stn)

  "Relax d-edges in current STN.
   Previously, relaxation is performed by switching Removed? mark to T.

   This function catches d-edge with T mark, relax their ub and lb to infinity,
   and changes Removed? to NIL."

  (dolist (event-printing events-in-stn)

;;; (format t "~%[Relaxation] event: ~a ub: ~a lb: ~a status: ~a~%"
;;;     event-printing (event-lb event-printing)
;;;     (event-ub event-printing) (event-status event-printing))

    (dolist (d-edge (event-successors event-printing))

;;;   (format t "[edge-pre-processed] event-successors edges: ~a  ~
;;;                 removed?: ~a ub: ~a lb?: ~a  removed?: ~a~%"
;;;       d-edge (d-edge-removed? d-edge) (d-edge-ub d-edge)
;;;       (d-edge-lower-bound? d-edge) (d-edge-removed? d-edge))

      (when (d-edge-removed? d-edge)

        (setf (d-edge-removed? d-edge) nil)

        (when (and (not (eql (d-edge-ub d-edge) +infinity+))
                   (not (eql (d-edge-ub d-edge) +-infinity+)))

          (when (d-edge-lower-bound? d-edge)

            (setf (d-edge-ub d-edge)
                  (+ 1000000 (d-edge-ub d-edge))))

          (when (not (d-edge-lower-bound? d-edge))

            (setf (d-edge-ub d-edge)
                  (+ 1000000 (d-edge-ub d-edge)))))))))


;; NOTE: The following should follow the last code block, before )))
;;; but it causes linting error
;; (format t "[edge-modifed      ] event-successors edges: ~a  ~
;;                 removed?: ~a ub: ~a lb?: ~a  removed?: ~a~%"
;;               d-edge (d-edge-removed? d-edge) (d-edge-ub d-edge)
;;               (d-edge-lower-bound? d-edge) (d-edge-removed? d-edge))
