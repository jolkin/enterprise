(uiop:define-package #:opsat-v3/ordering/state-theory/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/ordering/cdito/all
          #:opsat-v3/ordering/state-theory/main-component
          #:opsat-v3/ordering/state-theory/sv-info
          #:opsat-v3/ordering/state-theory/abstract-line
          #:opsat-v3/ordering/abstract-point
          #:opsat-v3/ordering/utils)
  (:import-from :odo)
  (:export #:make-state-theory))

(in-package #:opsat-v3/ordering/state-theory/all)

(setup-logger)

(defsection @opsat-v3-dev/ordering/state-theory/all (:title "state-theory"
                                                     :export-children t)
  (@opsat-v3-dev/ordering/state-theory/main-component section)
  (@opsat-v3-dev/ordering/state-theory/sv-info section)
  (@opsat-v3-dev/ordering/state-theory/abstract-line section)

  (make-state-theory function)
  (state-theory-checking function)
  (mc-to-formula function)
  (display-csps function))


(defun make-state-theory (order state-plan apa)
  (make-theory
   :checking-function #'state-theory-checking
   :incremental-p nil
   :order order
   :args (list :state-plan state-plan :apa apa :al (make-al apa state-plan order))))


(defun state-theory-checking (&key order args)
  (let* ((state-plan (getf args :state-plan))
         (apa (getf args :apa))
         (al (make-al apa state-plan order))
         csps-consistent? mc)
    (display-csps al order apa)

    (unless (odo:goal-episode-list state-plan)
      (return-from state-theory-checking (values t nil)))

    (multiple-value-setq (csps-consistent? mc)
        (al-consistent? al))

    (if csps-consistent?
        (values t nil)
        (progn
          ;; (format t "State Consistent? :~A --- ~A ~%" csps-consistent? (mc2formula mc apa state-plan))
          (values nil (mc-to-formula mc apa al))))))

(defun mc-to-formula (mc apa al)
  (let ((mfs (mc-mfs mc))
        (table (event-idx-table apa))
        formula)
    (loop
       :for mf :in mfs
       :for episodes := (union (mf-constant-eps mf) (mf-uniform-eps mf))
       :do
       (loop
          :for a-ep-name :in episodes
          :for a-ep := (gethash a-ep-name (al-episode-table al))
          :for a-start-idx := (gethash (odo:name (odo:start-event a-ep)) table)
          :for a-end-idx := (gethash (odo:name (odo:end-event a-ep)) table)
          :do
          (loop
             :for b-ep-name :in episodes
             :for b-ep := (gethash b-ep-name (al-episode-table al))
             :for b-start-idx := (gethash (odo:name (odo:start-event b-ep)) table)
             :for b-end-idx := (gethash (odo:name (odo:end-event b-ep)) table)
             :unless (equal a-ep-name b-ep-name)
             :do (push (cons a-end-idx b-start-idx) formula))))
    formula))

(defun display-csps (al total-order apa)
  (format nil "---Display!--- ~%")
  (loop
     :for idx-i :from 0 :upto (- (length apa) 1)
     :for i := (aref total-order idx-i)
     :for ap-i := (aref apa i)
     :do
     (let* ((event-i (ap-event ap-i)))
       (format nil " ~A-[~A] ~A: ~A ~%"
               idx-i i event-i
               (if (gethash i (al-mc-table al))  "[MC]" " ")))))
