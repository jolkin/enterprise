(uiop:define-package #:opsat-v3/ordering/state-theory/abstract-line
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/csp-solver
          #:opsat-v3/ordering/utils
          #:opsat-v3/ordering/abstract-point
          #:opsat-v3/ordering/state-theory/sv-info
          #:opsat-v3/ordering/state-theory/main-component)
  (:import-from :odo)
  (:export :make-al
   :al-consistent?
           :al-order
   :al-marks
           :al-mc-table
   :al-di-table
           :al-csp-table
   :al-consistent?-table
           :al-episode-table))

(in-package #:opsat-v3/ordering/state-theory/abstract-line)

(setup-logger)

(defsection @opsat-v3-dev/ordering/state-theory/abstract-line (:title "abstract line")
  (abstract-line class)
  (al-order generic-function)
  (al-marks generic-function)
  (al-mc-table generic-function)
  (al-di-table generic-function)
  (al-csp-table generic-function)
  (al-consistent?-table generic-function)
  (al-episode-table generic-function)
  (make-al function)
  (al-consistent? function))

(defclass abstract-line ()
  ;; NOTE The key is `EVENT IDX ` INSTEAD OF `ORDER POSITION`
  ((order
    :initarg :order
    :accessor al-order)
   (marks
    :initarg :marks
    :accessor al-marks)
   (mc-table
    :initarg :mc-table
    :accessor al-mc-table)
   (csp-table
    :initarg :csp-table
    :accessor al-csp-table)
   (consistent?-table
    :initarg :consistent?-table
    :accessor al-consistent?-table)
   (episode-table
    :initarg :episode-table
    :accessor al-episode-table)))

(defun make-al (apa state-plan
                &optional (order (make-array (length apa) :initial-contents (loop :for i
                                                                                  :upto (1- (length apa))
                                                                                  :collect i))))
  (let* ((mf-table (make-hash-table :test #'equal))
         (mc-table (make-hash-table :test #'equal))
         (csp-table (make-hash-table :test #'equal))
         (consistent?-table (make-hash-table :test #'equal))
         (sv-info-table (make-hash-table :test #'equal))
         csp
         mfs
         (episode-table (make-hash-table :test #'equal)))

    ;; build episode table
    (loop
      :with episode-it := (odo:goal-episode-iterator state-plan)
      :until (odo:it-done episode-it)
      :for episode := (odo:it-next episode-it)
      :do (setf (gethash (odo:name episode) episode-table) episode))


    (loop
      ;; `HASH-TABLE`: `STATE-VARIABLE` --> `STATE-VARIABLE-INFO`
      :with last-idx-w-mf := nil
      :with search-mf? := nil
      :with channel-constraints := nil
      :with mf-constant-episodes := nil
      :with mf-uniform-episodes := nil
      :for event-idx :across order
      :for ap := (aref apa event-idx)
      :do
         (let ((start-episodes (ap-start-episodes ap))
               (to-episodes (ap-to-episodes ap)))
           ;; (format t "---------~%AE-~A ~A ~%" event-idx (ap-event ap))
           ;; (format t "Start:~A~%To:~A ~%" start-episodes to-episodes)
           ;; (format t "~%Before Processing:~%Channel:~A~%Constant:~A~%Uniform:~A~%"
           ;;         channel-constraints mf-constant-episodes mf-uniform-episodes)

           ;; When the event ends some episode, a main frame is found
           (when (and search-mf? to-episodes)
             ;; Record a `MAIN FRAME`
             (setf (gethash event-idx mf-table) (make-mf :constant-eps mf-constant-episodes
                                                         :uniform-eps mf-uniform-episodes))
             ;; (format t "[Found Main Frame]: ~A~%" (gethash event-idx mf-table))

             ;; When `CHANNEL CONSTRAINTS` are empty,
             ;; A `CSP` and a `MAIN COMPONENT` are recorded for previous events.
             (unless channel-constraints
               (when last-idx-w-mf
                 (setf (gethash last-idx-w-mf csp-table) csp)
                 (setf (gethash last-idx-w-mf consistent?-table) :unknown)
                 (setf (gethash last-idx-w-mf mc-table) (make-mc mfs)))
               (setf csp (odo:make-csp))
               (setf mfs nil))

             ;; Cumulate `MAIN FRAME`s
             (push (gethash event-idx mf-table) mfs)
             ;; Update `STATE VARIABLES INFO TABLE` by adding `UNIFORM EPISODES`
             (update-sv-info-table :add mf-uniform-episodes sv-info-table episode-table)
             ;; Create `CONSTRAINT`s wrt the found `MAIN FRAME`s
             (add-constraints mf-constant-episodes sv-info-table csp episode-table)
             (add-constraints mf-uniform-episodes sv-info-table csp episode-table)
             ;; Delete `SV INFO` of `UNIFORM EPISODES`
             (update-sv-info-table :delete mf-uniform-episodes sv-info-table episode-table)
             ;; Refresh `CHANNEL CONSTRAINTS`
             (setf channel-constraints mf-constant-episodes)
             ;; Block searching until episodes are increasing
             (setf search-mf? nil)
             ;; Record current `AP` as last `AP` containing `MAIN FRAME`
             (setf last-idx-w-mf event-idx))

           ;; Remove `TO EPISODE`s
           (loop
             :for episode-name :in to-episodes
             :for episode := (gethash episode-name episode-table)
             :do
                (setf mf-uniform-episodes (remove episode-name mf-uniform-episodes)))
           ;; (format t "~%After deleting:~%Channel:~A~%Constant:~A~%Uniform:~A~%"
           ;;         channel-constraints mf-constant-episodes mf-uniform-episodes)

           ;; When the EVENT starts some episode, a main frame begins to be collected.
           (when (and (null search-mf?)
                      start-episodes)
             (setf search-mf? t))

           ;; Add `START EPISODE`s
           (loop
             :for episode-name :in start-episodes
             :for episode := (gethash episode-name episode-table)
             :do
                (push episode-name mf-uniform-episodes)))
      :finally
         (setf (gethash last-idx-w-mf csp-table) csp)
         (setf (gethash last-idx-w-mf consistent?-table) :unknown)
         (setf (gethash last-idx-w-mf mc-table) (make-mc mfs)))

    (make-instance 'abstract-line
                   :order order
                   :mc-table mc-table
                   :csp-table csp-table
                   :consistent?-table consistent?-table
                   :episode-table episode-table)))

;; (defun update-al (al new-marks apa state-plan)
;;   (with-slots (order marks mc-table csp-table consistent?-table) al
;;     (let ((change (net-change marks new-marks)))
;;       (loop
;;          :for (a b) :in change
;;          :do ? )
;;       (setf marks (copy-list new-marks)))))

(defun al-consistent? (al)
  ;; (format t "---AL Consistent? ~%")
  (let* ((csp-table (al-csp-table al))
         (consistent?-table (al-consistent?-table al))
         (mc-table (al-mc-table al)))
    (loop
      :for event-idx :being :the :hash-keys :of consistent?-table
        :using (hash-value consistent?)
      :for csp := (gethash event-idx csp-table)
      :do
         ;; (format t "CSP ~%")
         ;; (loop :for con :in (odo:constraint-list csp) :do (format t "~A ~%" con))
         ;; (format t " Check Event-Idx-[~A] ~%" event-idx)
         (ecase consistent?
           (:failed
            (error "The Inconsistency should be but wasn't resolved by ITO"))
           (:consistent t)
           (:unknown
            (let ((consistent? (next-solution (make-csp-solver csp))))
              (format nil "CSP Consistent? ~A ~%" (not (null consistent?)))
              (if consistent?
                  (progn
                    (setf (gethash event-idx (al-consistent?-table al)) :consistent))
                  (progn (setf (gethash event-idx (al-consistent?-table al)) :failed)
                         (let* ((mc (gethash event-idx mc-table)))
                           (return-from al-consistent? (values nil mc)))))))))
    (return-from al-consistent? (values t nil))))


;; (defun di-of-mc (mc apa state-plan table order rorder episode-table)
;;   (let ((episodes (mc-eps mc))
;;         starts ends)
;;     (break)
;;     (loop
;;        :for ep-name :in episodes
;;        :for ep := (gethash ep-name episode-table)
;;        :for start-idx := (gethash (event-name (episode-start-event ep)) table)
;;        :for end-idx := (gethash (event-name (episode-end-event ep)) table)
;;        :do
;;        (push start-idx starts)
;;        (push end-idx ends))
;;     (format t "-MC->DI [Before] Starts:~A Ends:~A ~%" starts ends)
;;     (setf starts (ordered-sort starts order rorder))
;;     (setf ends (ordered-sort ends order rorder))
;;     (format t "-MC->DI [After] Starts:~A Ends:~A ~%" starts ends)
;;     (list :starts starts :ends ends)))
