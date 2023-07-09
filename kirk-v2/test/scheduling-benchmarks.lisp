(in-package #:kirk-v2-tests)

(fiveam:def-suite :kirk-v2/scheduling-benchmarks :in :kirk-v2)
(fiveam:in-suite :kirk-v2/scheduling-benchmarks)

;; (defun create-first-and-last (activity-idx)
;;   "Create symbols for the first and last event in activity i"
;;   (list (make-symbol (format nil "Start:~A" activity-idx))
;;         (make-symbol (format nil "End:~A" activity-idx))))

;; (defun make-installation-stnu (num-activities num-dishes num-astronauts &optional (avg-activity-time 50))
;;   "An activity representing an astronaut setting up an array of satellite dishes"
;;   (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :dish-installation))
;;         (limiting-consumable (* num-activities avg-activity-time))
;;         (all-start (make-symbol "ALL:START"))
;;         (all-end (make-symbol "ALL:END"))
;;         ;; generate the firsts and lasts to link together activities
;;         (firsts-and-lasts
;;           (loop for i upto (1- num-activities)
;;                 collect (create-first-and-last i))))

;;     ;; limiting consumable across the whole STNU
;;     (make-instance 'tn:simple-temporal-constraint
;;                    :network stnu
;;                    :from-event all-start
;;                    :to-event all-end
;;                    :lower-bound 0
;;                    :upper-bound limiting-consumable)

;;     ;; constraint from the start of the EVA to the first activity
;;     (make-instance 'tn:simple-temporal-constraint
;;                    :network stnu
;;                    :from-event all-start
;;                    :to-event (first (first firsts-and-lasts))
;;                    :lower-bound 0
;;                    :upper-bound +inf+)

;;     (dotimes (i num-activities)
;;       ;; link the end of this activity to the start of the next one
;;       (if (> i 0)
;;           (make-instance 'tn:simple-temporal-constraint
;;                          :network stnu
;;                          :from-event (elt (elt firsts-and-lasts (1- i)) 1)
;;                          :to-event (first (elt firsts-and-lasts i))
;;                          :lower-bound 0
;;                          :upper-bound +inf+))

;;       (let ((dish-installations (loop for j upto (1- num-dishes)
;;                                       collect (make-symbol (format nil "Dish-Install:~A:~A:~A" i j (mod j num-astronauts)))))
;;             (first-and-last (elt firsts-and-lasts i))
;;             ;; create dish installation acknowledgements
;;             (dish-acks (loop for j upto (1- num-dishes)
;;                              collect (make-symbol (format nil "Dish-Ack:~A:~A" i j))))
;;             (all-installed (make-symbol (format nil "Ground-Sees-All:~A" i)))
;;             (install-confirmation (make-symbol (format nil "Crew-Gets-Confirmation:~A" i)))
;;             (cleanup (make-symbol (format nil "Cleanup:~A" i))))

;;         ;; The STNU is built up in a look-behind pattern, eg. linking dish (1- i) to i
;;         (dotimes (j num-dishes)
;;           ;; first link all the initial dish installations
;;           (if (< (- j num-astronauts) 0)
;;               ;; this is the crew's first activity
;;               ;; create a link from the start of this activity to this installation
;;               ;; this link is also constrained by the fact that the installations needs to be received in order
;;               (make-instance 'tn:simple-temporal-constraint
;;                              :network stnu
;;                              :from-event (first first-and-last)
;;                              :to-event (elt dish-installations j)
;;                              :lower-bound 5
;;                              :upper-bound 15)

;;               ;; create a link from the astronaut's last installation to this one
;;               ;; this link is also constrained by the fact that the installations needs to be received in order
;;               (let ((lower-bound (random 8)))
;;                 (make-instance 'tn:simple-temporal-constraint
;;                              :network stnu
;;                              :from-event (elt dish-installations (- j num-astronauts))
;;                              :to-event (elt dish-installations j)
;;                              :lower-bound 1
;;                              :upper-bound +inf+)))

;;           ;; now link the dish installations to their receipt on the ground
;;           (let* ((lower-bound (random 5))
;;                  (upper-bound (+ lower-bound (random 5)))
;;                  (min-observation-delay (random 2))
;;                  (max-observation-delay (+ min-observation-delay (random 4))))
;;             (make-instance 'tn:simple-contingent-temporal-constraint
;;                            :network stnu
;;                            :from-event (elt dish-installations j)
;;                            :to-event (elt dish-acks j)
;;                            :lower-bound 1
;;                            :upper-bound 10
;;                            :min-observation-delay 1
;;                            :max-observation-delay 2))

;;           ;; make sure the bandwidth tests are staggered
;;           (if (> j 0)
;;               (make-instance 'tn:simple-temporal-constraint
;;                              :network stnu
;;                              :from-event (elt dish-acks (1- j))
;;                              :to-event (elt dish-acks j)
;;                              :lower-bound 1
;;                              :upper-bound 10)))

;;         ;; the last installation needs to be acknowledged so the crew knows all are done
;;         (make-instance 'tn:simple-temporal-constraint
;;                        :network stnu
;;                        :from-event (elt dish-acks (1- num-dishes))
;;                        ;; :to-event all-installed
;;                        :to-event (elt first-and-last 1)
;;                        :lower-bound 0
;;                        :upper-bound +inf+)

;;         ;; link each astronaut's last dish installation to the cleanup event
;;         (loop for j from (1- num-dishes) downto (- num-dishes num-astronauts)
;;               do (make-instance 'tn:simple-temporal-constraint
;;                                 :network stnu
;;                                 :from-event (elt dish-installations j)
;;                                 ;; :to-event cleanup
;;                                 :to-event (elt first-and-last 1)
;;                                 :lower-bound 5
;;                                 :upper-bound +inf+))))

;;     ;; constraint from the end of the last activity to the end of the EVA
;;     (make-instance 'tn:simple-temporal-constraint
;;                    :network stnu
;;                    :from-event (elt (elt firsts-and-lasts (1- num-activities)) 1)
;;                    :to-event all-end
;;                    :lower-bound 0
;;                    :upper-bound +inf+)

;;     stnu))

(defun make-symbols-hash-parallel-install (i j)
  "Create a hash of all the symbols for EV i activity j"
  (let ((activities (make-hash-table)))
    (setf (gethash 'start activities)
          (make-symbol (format nil "Start:~A:~A" i j)))
    (setf (gethash 'traverse activities)
          (make-symbol (format nil "Traverse:~A:~A" i j)))
    (setf (gethash 'install activities)
          (make-symbol (format nil "Install:~A:~A" i j)))
    (setf (gethash 'confirm activities)
          (make-symbol (format nil "Confirm:~A:~A" i j)))
    activities))

(defun generate-xeva-parallel-install-stnu-with-random-links (num-activities num-ev)
  "Generate a parallel dish installation with random-ish links"
  (let* ((stnu (tn:make-simple-temporal-network-with-uncertainty :stnu))
         (all-activities (loop :for i :from 0 :to (1- num-ev)
                               :collect (loop :for j :from 0 :to (1- num-activities)
                                              :collect (make-symbols-hash-parallel-install i j))))
         (limiting-consumable (* num-activities (+ 50 (random 11)))))

    ;; limiting consumable across the whole STNU
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound limiting-consumable)

    (dotimes (i num-ev)
      (dotimes (j num-activities)
        (if (= j 0)
            ;; The first activity for this EV should attach to the start of the STNU
            (let ((activities (elt (elt all-activities i) j)))
              (make-instance 'tn:simple-temporal-constraint
                             :network stnu
                             :from-event (intern "ALL:START")
                             :to-event (gethash 'start activities)
                             :lower-bound 0
                             :upper-bound +inf+)))

        ;; traverse
        (let* ((lower-bound (random 1))
               (upper-bound (+ 10 (random 11)))
               (activities (elt (elt all-activities i) j)))
          (make-instance 'tn:simple-contingent-temporal-constraint
                         :network stnu
                         :from-event (gethash 'start activities)
                         :to-event (gethash 'traverse activities)
                         :lower-bound lower-bound
                         :upper-bound upper-bound))

        ;; install the dish
        (let* ((lower-bound (random 1))
               (upper-bound (+ lower-bound 10 (random 6)))
               (activities (elt (elt all-activities i) j)))
          (make-instance 'tn:simple-temporal-constraint
                         :network stnu
                         :from-event (gethash 'traverse activities)
                         :to-event (gethash 'install activities)
                         :lower-bound lower-bound
                         :upper-bound upper-bound))

        ;; confirm the installation
        (let* ((max-obs-delay (* 1 (cl-randist:random-exponential 7.5d0)))
               (upper-bound (random 21)))
          (make-instance 'tn:simple-contingent-temporal-constraint
                         :network stnu
                         :from-event (gethash 'install (elt (elt all-activities i) j))
                         :to-event (gethash 'confirm (elt (elt all-activities i) j))
                         :lower-bound 0
                         :upper-bound upper-bound
                         :min-observation-delay 0
                         :max-observation-delay max-obs-delay))

        ;; let the next EV know they can confirm so long as its not the first EV on the first activity
        (if (and
             ;; its not the last EV on the last activity
             (< j (1- num-activities)) (< i (1- num-ev)))
            (let* ((other-i (mod (1+ i) num-ev)) ;; the next EV in the list
                   (other-j (if (= other-i 0) (1+ j) j)) ;; if the next EV is the first, then increment the activity
                   (activities (elt (elt all-activities i) j))
                   (other-activities (elt (elt all-activities other-i) other-j)))
              (make-instance 'tn:simple-temporal-constraint
                             :network stnu
                             :from-event (gethash 'confirm activities)
                             :to-event (gethash 'install other-activities)
                             :lower-bound 0
                             :upper-bound +inf+)))

        (if (< j (1- num-activities))
            ;; wrap up this activity
            (let* ((lower-bound (random 11))
                   ;; ub - lb must be >= than the confirmation delay for DelC
                   (upper-bound (+ lower-bound 4 (random 7))))
              (let ((activities (elt (elt all-activities i) j))
                    (next-event (gethash 'start (elt (elt all-activities i) (1+ j)))))
                (make-instance 'tn:simple-temporal-constraint
                               :network stnu
                               :from-event (gethash 'confirm activities)
                               :to-event next-event
                               :lower-bound lower-bound
                               :upper-bound upper-bound)))

            ;; this is the last activity so take your time wrapping up the EVA
            (let ((activities (elt (elt all-activities i) j)))
              (make-instance 'tn:simple-temporal-constraint
                             :network stnu
                             :from-event (gethash 'confirm activities)
                             :to-event (intern "ALL:END")
                             :lower-bound 0
                             :upper-bound +inf+)))))

    (values stnu
            (tc:variable-delay-controllable? stnu))))

(fiveam:def-test benchmark-satellite-installation ()

  (let (vdc-stnu)
    (loop :when (multiple-value-bind (maybe-vdc-stnu controllable-p)
                    (generate-xeva-parallel-install-stnu-with-random-links 4 4)
                  (when controllable-p
                    (setf vdc-stnu maybe-vdc-stnu))
                  controllable-p)
            :do (let* ((scheduler (make-instance 'sched:dynamic-scheduler :vdc-stnu vdc-stnu))
                       (timer (benchmark:make-timer)))

                  (loop :for i :upto 99
                        :do (benchmark:with-sampling (timer))
                            (tc:variable-delay-controllable? vdc-stnu))

                  ;; in seconds
                  (benchmark:report timer)
                  (benchmark:do-metrics (metric timer)
                    (format t "~A Average: ~A~%" (class-of metric)
                            (benchmark:compute :average metric)))
                  (is-true nil)))))
