(uiop:define-package #:opsat-v3/ordering/abstract-point
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/ordering/time-theory/stn
          #:opsat-v3/ordering/utils)
  (:import-from :odo)
  (:export :init-abstract-point-array
           :make-abstract-point
           :ap-event
           :ap-type
           :ap-precedent-events
           :ap-to-episodes
           :ap-start-episodes
           :event-idx-table
           :display-ordered-events))

(in-package #:opsat-v3/ordering/abstract-point)

(setup-logger)

(defsection @opsat-v3-dev/ordering/abstract-point (:title "abstract point"
                                                   :export-children t)
  (abstract-point class)
  (ap-event generic-function)
  (ap-type generic-function)
  (ap-precedence-events generic-function)
  (ap-to-episodes generic-function)
  (ap-start-episodes generic-function)
  (make-abstract-point function)
  (initi-abstract-point-array function)
  (init-precedence-apsp function)
  (event-idx-table function)
  (display-ordered-events function))

(defclass abstract-point ()
  ((event
    :initarg :event
    :accessor ap-event)
   (type
    :initarg :type
    :accessor ap-type)
   (precedent-events
    :initarg :precedent-events
    :accessor ap-precedent-events)
   (to-episodes
    :initarg :to-episodes
    :accessor ap-to-episodes)
   (start-episodes
    :initarg :start-episodes
    :accessor ap-start-episodes)))

(defun make-abstract-point (event &key (type nil)
                                    (precedent-events nil)
                                    (to-episodes nil)
                                    (start-episodes nil))
  (make-instance 'abstract-point
                 :type type
                 :event event
                 :precedent-events precedent-events
                 :to-episodes to-episodes
                 :start-episodes start-episodes))

(defun init-abstract-point-array (state-plan stn)
  (let* ((event-list (mapcar #'(lambda (event) (odo:name event))
                             (odo:event-list state-plan)))
         (abstract-point-list (mapcar #'(lambda (event) (make-abstract-point event)) event-list))
         (abstract-point-array (make-array (length abstract-point-list)
                                           :initial-contents abstract-point-list)))

    (init-precedence-apsp abstract-point-array stn)

    ;; Initialize `START EPISODE`s and `TO EPISODE`s
    (loop
       :with episode-it := (odo:goal-episode-iterator state-plan)
       :until (odo:it-done episode-it)
       :for episode := (odo:it-next episode-it)
       :do
       (let* ((episode-name (odo:name episode))
              (from-event (odo:name (odo:start-event episode)))
              (to-event (odo:name (odo:end-event episode)))
              (from-event-idx (position from-event event-list))
              (to-event-idx (position to-event event-list))
              (from-event-abstract-point (aref abstract-point-array from-event-idx))
              (to-event-abstract-point (aref abstract-point-array to-event-idx)))
         (push episode-name (ap-start-episodes from-event-abstract-point))
         (push episode-name (ap-to-episodes to-event-abstract-point))))

    ;; Initialize `TYPE`s of `ABSTRACT POINT`
    (loop
       :for abstract-point :across abstract-point-array
       :do
       (let ((start-episodes (ap-start-episodes abstract-point))
             (to-episodes (ap-to-episodes abstract-point)))
         (cond
           ((and start-episodes to-episodes)
            (setf (ap-type abstract-point) :SE))
           (start-episodes
            (setf (ap-type abstract-point) :S))
           (to-episodes
            (setf (ap-type abstract-point) :E))
           (t
            (setf (ap-type abstract-point) :N)))))

    ;; Sort `ABSTRACT POINT ARRAY` wrt `PRECEDENT EVENT`s
    ;; TODO: Improve efficiencey by applying AC-3
    (loop
       :until (loop
                 :for i :upto (1- (length abstract-point-array))
                 :always (loop
                            :for j :upto (1- i)
                            :never (let* ((ap (aref abstract-point-array i))
                                          (event (ap-event ap))
                                          (previous-ap (aref abstract-point-array j))
                                          (precedent-events (ap-precedent-events previous-ap)))
                                     (when (and precedent-events
                                                (find event precedent-events))
                                       (rotatef (nth i event-list)
                                                (nth j event-list))
                                       (rotatef (aref abstract-point-array i)
                                                (aref abstract-point-array j))
                                       t))
                            :finally (return t))
                 :finally (return t)))

    abstract-point-array))

(defun init-precedence-apsp (apa stn)
  ;; REMINDER: No need to include dummy start event here.
  (let (apsp-full-keyed apsp-keyed-sol neg-cycle)
    (multiple-value-setq (apsp-full-keyed apsp-keyed-sol neg-cycle)
      (stn-consistent-apsp? stn))
    (loop
       :for from-ap :across apa
       :for from-event := (ap-event from-ap)
       :do (loop
              :for to-ap :across apa
              :for to-event := (ap-event to-ap)
              :do
              (unless (equal from-event to-event)
                (let* ((lb (- (get-apsp-cost apsp-keyed-sol to-event from-event)))
                       (ub (get-apsp-cost apsp-keyed-sol from-event to-event)))
                  (cond
                    ((and (< lb 0) (<= ub 0))
                     (setf (ap-precedent-events from-ap)
                           (union (list to-event) (ap-precedent-events from-ap))))
                    ((and (>= lb 0) (> ub 0))
                     (setf (ap-precedent-events to-ap)
                           (union (list from-event) (ap-precedent-events to-ap)))))))))
    (loop :for ap :across apa :do (format nil "~A: ~A ~%" (ap-event ap) (ap-precedent-events ap)))
    apa))

(defun event-idx-table (apa)
  (loop
     :with table := (make-hash-table :test #'equal)
     :for ap :across apa
     :for event := (ap-event ap)
     :for idx := 0 :then (1+ idx)
     :do (setf (gethash event table) idx)
     :finally (return table)))

(defun display-ordered-events (total-order apa)
  (loop
     :initially (format t "~% [Event Order]: ~%")
     :for idx-i :from 0 :upto (- (length apa) 1)
     :for i := (aref total-order idx-i)
     :for event-i := (ap-event (aref apa i))
     :do (format t " ~A>~A" idx-i event-i)))
