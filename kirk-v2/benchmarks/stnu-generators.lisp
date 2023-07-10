(in-package #:kirk-v2/benchmarks)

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

(defun randint (max)
  "Get a random integer in [0, max]"
  (round (* max (cl-randist:random-uniform))))

(defun make-random-installation-stnu (num-activities num-ev)
  "Generate a parallel dish installation with random-ish links"
  (let* ((stnu (tn:make-simple-temporal-network-with-uncertainty :stnu))
         (all-activities (loop :for i :from 0 :to (1- num-ev)
                               :collect (loop :for j :from 0 :to (1- num-activities)
                                              :collect (make-symbols-hash-parallel-install i j))))
         (limiting-consumable (* num-activities (+ 50 (randint 10)))))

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
        (let* ((lower-bound 0)
               (upper-bound (+ 10 (randint 10)))
               (activities (elt (elt all-activities i) j)))
          (make-instance 'tn:simple-contingent-temporal-constraint
                         :network stnu
                         :from-event (gethash 'start activities)
                         :to-event (gethash 'traverse activities)
                         :lower-bound lower-bound
                         :upper-bound upper-bound))

        ;; install the dish
        (let* ((lower-bound (randint 1))
               (upper-bound (+ lower-bound 10 (randint 5)))
               (activities (elt (elt all-activities i) j)))
          (make-instance 'tn:simple-temporal-constraint
                         :network stnu
                         :from-event (gethash 'traverse activities)
                         :to-event (gethash 'install activities)
                         :lower-bound lower-bound
                         :upper-bound upper-bound))

        ;; confirm the installation
        (let* ((max-obs-delay (randint 9))
               (upper-bound (randint 20)))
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
            (let* ((lower-bound (randint 10))
                   ;; ub - lb must be >= than the confirmation delay for DelC
                   (upper-bound (+ lower-bound 4 (randint 6))))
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

    (values stnu (tc:variable-delay-controllable? stnu))))
