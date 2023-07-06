(in-package #:kirk-v2-tests)

(fiveam:def-suite :kirk-v2/scheduling-benchmarks :in :kirk-v2)
(fiveam:in-suite :kirk-v2/scheduling-benchmarks)

(defun dish-installation-activity (num-activities num-dishes num-astronauts &optional (avg-activity-time 50))
  "An activity representing an astronaut setting up an array of satellite dishes"
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :dish-installation))
        (limiting-consumable (* num-activities avg-activity-time))
        (all-start (make-symbol "ALL:START"))
        (all-end (make-symbol "ALL:END"))
        ;; generate the firsts and lasts to link together activities
        (firsts-and-lasts
          (loop for i upto (1- num-activities)
                collect (create-first-and-last i))))

    ;; limiting consumable across the whole STNU
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event all-start
                   :to-event all-end
                   :lower-bound 0
                   :upper-bound limiting-consumable)

    ;; constraint from the start of the EVA to the first activity
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event all-start
                   :to-event (first (first firsts-and-lasts))
                   :lower-bound 0
                   :upper-bound +inf+)

    (dotimes (i num-activities)
      ;; link the end of this activity to the start of the next one
      (if (> i 0)
          (make-instance 'tn:simple-temporal-constraint
                         :network stnu
                         :from-event (elt (elt firsts-and-lasts (1- i)) 1)
                         :to-event (first (elt firsts-and-lasts i))
                         :lower-bound 0
                         :upper-bound +inf+))

      (let ((dish-installations (loop for j upto (1- num-dishes)
                                      collect (make-symbol (format nil "Dish-Install:~A:~A:~A" i j (mod j num-astronauts)))))
            (first-and-last (elt firsts-and-lasts i))
            ;; create dish installation acknowledgements
            (dish-acks (loop for j upto (1- num-dishes)
                             collect (make-symbol (format nil "Dish-Ack:~A:~A" i j))))
            (all-installed (make-symbol (format nil "Ground-Sees-All:~A" i)))
            (install-confirmation (make-symbol (format nil "Crew-Gets-Confirmation:~A" i)))
            (cleanup (make-symbol (format nil "Cleanup:~A" i))))

        ;; The STNU is built up in a look-behind pattern, eg. linking dish (1- i) to i
        (dotimes (j num-dishes)
          ;; first link all the initial dish installations
          (if (< (- j num-astronauts) 0)
              ;; this is the crew's first activity
              ;; create a link from the start of this activity to this installation
              ;; this link is also constrained by the fact that the installations needs to be received in order
              (make-instance 'tn:simple-temporal-constraint
                             :network stnu
                             :from-event (first first-and-last)
                             :to-event (elt dish-installations j)
                             :lower-bound 5
                             :upper-bound 15)

              ;; create a link from the astronaut's last installation to this one
              ;; this link is also constrained by the fact that the installations needs to be received in order
              (let ((lower-bound (random 8)))
                (make-instance 'tn:simple-temporal-constraint
                             :network stnu
                             :from-event (elt dish-installations (- j num-astronauts))
                             :to-event (elt dish-installations j)
                             :lower-bound 1
                             :upper-bound +inf+)))

          ;; now link the dish installations to their receipt on the ground
          (let* ((lower-bound (random 5))
                 (upper-bound (+ lower-bound (random 5)))
                 (min-observation-delay (random 2))
                 (max-observation-delay (+ min-observation-delay (random 4))))
            (make-instance 'tn:simple-contingent-temporal-constraint
                           :network stnu
                           :from-event (elt dish-installations j)
                           :to-event (elt dish-acks j)
                           :lower-bound 1
                           :upper-bound 10
                           :min-observation-delay 1
                           :max-observation-delay 2))

          ;; make sure the bandwidth tests are staggered
          (if (> j 0)
              (make-instance 'tn:simple-temporal-constraint
                             :network stnu
                             :from-event (elt dish-acks (1- j))
                             :to-event (elt dish-acks j)
                             :lower-bound 1
                             :upper-bound 10)))

        ;; the last installation needs to be acknowledged so the crew knows all are done
        (make-instance 'tn:simple-temporal-constraint
                       :network stnu
                       :from-event (elt dish-acks (1- num-dishes))
                       ;; :to-event all-installed
                       :to-event (elt first-and-last 1)
                       :lower-bound 0
                       :upper-bound +inf+)

        ;; link each astronaut's last dish installation to the cleanup event
        (loop for j from (1- num-dishes) downto (- num-dishes num-astronauts)
              do (make-instance 'tn:simple-temporal-constraint
                                :network stnu
                                :from-event (elt dish-installations j)
                                ;; :to-event cleanup
                                :to-event (elt first-and-last 1)
                                :lower-bound 5
                                :upper-bound +inf+))
))

        ;; let the crew know the installation was successful
        ;; (let* ((lower-bound (random 1))
        ;;        (upper-bound (+ lower-bound (random 4)))
        ;;        (min-observation-delay (random 2))
        ;;        (max-observation-delay (+ min-observation-delay (random 2))))
        ;;   (make-instance 'tn:simple-contingent-temporal-constraint
        ;;                  :network stnu
        ;;                  :from-event all-installed
        ;;                  :to-event install-confirmation
        ;;                  :lower-bound 5
        ;;                  :upper-bound 10
        ;;                  :min-observation-delay 1
        ;;                  :max-observation-delay 5))

        ;; ;; finish the activity
        ;; ;; the crew needs to know the installation was successful first...
        ;; (make-instance 'tn:simple-temporal-constraint
        ;;                :network stnu
        ;;                :from-event install-confirmation
        ;;                :to-event (elt first-and-last 1)
        ;;                :lower-bound 0
        ;;                :upper-bound +inf+)

        ;; ;; ...then they need to finish cleaning up
        ;; (let ((lower-bound (+ 2 (random 5))))
        ;;   (make-instance 'tn:simple-temporal-constraint
        ;;                  :network stnu
        ;;                  :from-event cleanup
        ;;                  :to-event (elt first-and-last 1)
        ;;                  :lower-bound 10
        ;;                  :upper-bound +inf+))))

    ;; constraint from the end of the last activity to the end of the EVA
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (elt (elt firsts-and-lasts (1- num-activities)) 1)
                   :to-event all-end
                   :lower-bound 0
                   :upper-bound +inf+)
    stnu))
