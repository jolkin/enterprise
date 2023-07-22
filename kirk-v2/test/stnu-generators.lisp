(in-package #:kirk-v2-tests)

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

(defun get-installation-stnu ()
  "A deterministic version of a 2x2 installation STNU"
  (let* ((num-ev 2)
         (num-activities 2)
         (stnu (tn:make-simple-temporal-network-with-uncertainty :stnu))
         (all-activities (loop :for i :from 0 :to num-ev
                               :collect (loop :for j :from 0 :to num-activities
                                              :collect (make-symbols-hash-parallel-install i j))))
         (limiting-consumable (* num-activities 50)))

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
               (upper-bound 15)
               (activities (elt (elt all-activities i) j)))
          (make-instance 'tn:simple-contingent-temporal-constraint
                         :network stnu
                         :from-event (gethash 'start activities)
                         :to-event (gethash 'traverse activities)
                         :lower-bound lower-bound
                         :upper-bound upper-bound))

        ;; install the dish
        (let* ((lower-bound 0)
               (upper-bound 10)
               (activities (elt (elt all-activities i) j)))
          (make-instance 'tn:simple-temporal-constraint
                         :network stnu
                         :from-event (gethash 'traverse activities)
                         :to-event (gethash 'install activities)
                         :lower-bound lower-bound
                         :upper-bound upper-bound))

        ;; confirm the installation
        (let* ((max-obs-delay 5)
               (upper-bound 10))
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
            (let* ((lower-bound 0)
                   ;; ub - lb must be >= than the confirmation delay for DelC
                   (upper-bound 10))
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

(defun big-installation-stnu ()
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :stnu)))
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound 104)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:0:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:0:0")
                   :to-event (intern "Install:0:0")
                   :lower-bound 1
                   :upper-bound 12)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:0:0")
                   :to-event (intern "Install:1:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:0:0")
                   :to-event (intern "Start:0:1")
                   :lower-bound 2
                   :upper-bound 7)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:0:1")
                   :to-event (intern "Install:0:1")
                   :lower-bound 1
                   :upper-bound 13)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:0:1")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:1:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:1:0")
                   :to-event (intern "Install:1:0")
                   :lower-bound 1
                   :upper-bound 15)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:1:0")
                   :to-event (intern "Install:2:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:1:0")
                   :to-event (intern "Start:1:1")
                   :lower-bound 3
                   :upper-bound 12)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:1:1")
                   :to-event (intern "Install:1:1")
                   :lower-bound 1
                   :upper-bound 12)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:1:1")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:2:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:2:0")
                   :to-event (intern "Install:2:0")
                   :lower-bound 1
                   :upper-bound 11)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:2:0")
                   :to-event (intern "Install:3:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:2:0")
                   :to-event (intern "Start:2:1")
                   :lower-bound 2
                   :upper-bound 10)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:2:1")
                   :to-event (intern "Install:2:1")
                   :lower-bound 1
                   :upper-bound 12)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:2:1")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:3:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:3:0")
                   :to-event (intern "Install:3:0")
                   :lower-bound 1
                   :upper-bound 12)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:3:0")
                   :to-event (intern "Start:3:1")
                   :lower-bound 5
                   :upper-bound 11)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:3:1")
                   :to-event (intern "Install:3:1")
                   :lower-bound 1
                   :upper-bound 15)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:3:1")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:0:0")
                   :to-event (intern "Traverse:0:0")
                   :lower-bound 1
                   :upper-bound 18
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:0:0")
                   :to-event (intern "Confirm:0:0")
                   :lower-bound 1
                   :upper-bound 7
                   :min-observation-delay 1
                   :max-observation-delay 6)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:0:1")
                   :to-event (intern "Traverse:0:1")
                   :lower-bound 1
                   :upper-bound 12
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:0:1")
                   :to-event (intern "Confirm:0:1")
                   :lower-bound 1
                   :upper-bound 8
                   :min-observation-delay 1
                   :max-observation-delay 6)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:1:0")
                   :to-event (intern "Traverse:1:0")
                   :lower-bound 1
                   :upper-bound 10
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:1:0")
                   :to-event (intern "Confirm:1:0")
                   :lower-bound 1
                   :upper-bound 11
                   :min-observation-delay 1
                   :max-observation-delay 6)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:1:1")
                   :to-event (intern "Traverse:1:1")
                   :lower-bound 1
                   :upper-bound 15
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:1:1")
                   :to-event (intern "Confirm:1:1")
                   :lower-bound 1
                   :upper-bound 5
                   :min-observation-delay 1
                   :max-observation-delay 4)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:2:0")
                   :to-event (intern "Traverse:2:0")
                   :lower-bound 1
                   :upper-bound 19
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:2:0")
                   :to-event (intern "Confirm:2:0")
                   :lower-bound 1
                   :upper-bound 9
                   :min-observation-delay 1
                   :max-observation-delay 8)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:2:1")
                   :to-event (intern "Traverse:2:1")
                   :lower-bound 1
                   :upper-bound 14
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:2:1")
                   :to-event (intern "Confirm:2:1")
                   :lower-bound 1
                   :upper-bound 18
                   :min-observation-delay 1
                   :max-observation-delay 6)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:3:0")
                   :to-event (intern "Traverse:3:0")
                   :lower-bound 1
                   :upper-bound 14
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:3:0")
                   :to-event (intern "Confirm:3:0")
                   :lower-bound 1
                   :upper-bound 19
                   :min-observation-delay 1
                   :max-observation-delay 7)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:3:1")
                   :to-event (intern "Traverse:3:1")
                   :lower-bound 1
                   :upper-bound 18
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:3:1")
                   :to-event (intern "Confirm:3:1")
                   :lower-bound 1
                   :upper-bound 1
                   :min-observation-delay 1
                   :max-observation-delay 1)
    stnu))

(defun small-installation-stnu ()
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :stnu)))
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound 53)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:0:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:0:0")
                   :to-event (intern "Install:0:0")
                   :lower-bound 1
                   :upper-bound 16)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:0:0")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:1:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:1:0")
                   :to-event (intern "Install:1:0")
                   :lower-bound 1
                   :upper-bound 14)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:1:0")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:0:0")
                   :to-event (intern "Traverse:0:0")
                   :lower-bound 1
                   :upper-bound 19
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:0:0")
                   :to-event (intern "Confirm:0:0")
                   :lower-bound 1
                   :upper-bound 2
                   :min-observation-delay 0
                   :max-observation-delay 1)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:1:0")
                   :to-event (intern "Traverse:1:0")
                   :lower-bound 1
                   :upper-bound 17
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:1:0")
                   :to-event (intern "Confirm:1:0")
                   :lower-bound 1
                   :upper-bound 2
                   :min-observation-delay 0
                   :max-observation-delay 0)
    stnu))

(defun big-installation-fast-fail ()
  (let ((stnu (tn:make-simple-temporal-network-with-uncertainty :stnu)))
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound 174)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:0:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:0:0")
                   :to-event (intern "Traverse:0:0")
                   :lower-bound 1
                   :upper-bound 13
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:0:0")
                   :to-event (intern "Install:0:0")
                   :lower-bound 1
                   :upper-bound 12)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:0:0")
                   :to-event (intern "Confirm:0:0")
                   :lower-bound 1
                   :upper-bound 1
                   :min-observation-delay 0
                   :max-observation-delay 3)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:0:0")
                   :to-event (intern "Install:1:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:0:0")
                   :to-event (intern "Start:0:1")
                   :lower-bound 4
                   :upper-bound 8)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:0:1")
                   :to-event (intern "Traverse:0:1")
                   :lower-bound 1
                   :upper-bound 16
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:0:1")
                   :to-event (intern "Install:0:1")
                   :lower-bound 1
                   :upper-bound 14)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:0:1")
                   :to-event (intern "Confirm:0:1")
                   :lower-bound 1
                   :upper-bound 13
                   :min-observation-delay 0
                   :max-observation-delay 8)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:0:1")
                   :to-event (intern "Install:1:1")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:0:1")
                   :to-event (intern "Start:0:2")
                   :lower-bound 7
                   :upper-bound 17)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:0:2")
                   :to-event (intern "Traverse:0:2")
                   :lower-bound 1
                   :upper-bound 13
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:0:2")
                   :to-event (intern "Install:0:2")
                   :lower-bound 1
                   :upper-bound 16)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:0:2")
                   :to-event (intern "Confirm:0:2")
                   :lower-bound 1
                   :upper-bound 5
                   :min-observation-delay 0
                   :max-observation-delay 7)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:0:2")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:1:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:1:0")
                   :to-event (intern "Traverse:1:0")
                   :lower-bound 1
                   :upper-bound 15
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:1:0")
                   :to-event (intern "Install:1:0")
                   :lower-bound 1
                   :upper-bound 15)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:1:0")
                   :to-event (intern "Confirm:1:0")
                   :lower-bound 1
                   :upper-bound 17
                   :min-observation-delay 0
                   :max-observation-delay 5)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:1:0")
                   :to-event (intern "Install:2:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:1:0")
                   :to-event (intern "Start:1:1")
                   :lower-bound 3
                   :upper-bound 11)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:1:1")
                   :to-event (intern "Traverse:1:1")
                   :lower-bound 1
                   :upper-bound 10
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:1:1")
                   :to-event (intern "Install:1:1")
                   :lower-bound 1
                   :upper-bound 13)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:1:1")
                   :to-event (intern "Confirm:1:1")
                   :lower-bound 1
                   :upper-bound 7
                   :min-observation-delay 0
                   :max-observation-delay 5)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:1:1")
                   :to-event (intern "Install:2:1")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:1:1")
                   :to-event (intern "Start:1:2")
                   :lower-bound 5
                   :upper-bound 14)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:1:2")
                   :to-event (intern "Traverse:1:2")
                   :lower-bound 1
                   :upper-bound 10
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:1:2")
                   :to-event (intern "Install:1:2")
                   :lower-bound 1
                   :upper-bound 12)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:1:2")
                   :to-event (intern "Confirm:1:2")
                   :lower-bound 1
                   :upper-bound 2
                   :min-observation-delay 0
                   :max-observation-delay 5)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:1:2")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:2:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:2:0")
                   :to-event (intern "Traverse:2:0")
                   :lower-bound 1
                   :upper-bound 17
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:2:0")
                   :to-event (intern "Install:2:0")
                   :lower-bound 1
                   :upper-bound 12)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:2:0")
                   :to-event (intern "Confirm:2:0")
                   :lower-bound 1
                   :upper-bound 12
                   :min-observation-delay 0
                   :max-observation-delay 2)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:2:0")
                   :to-event (intern "Install:3:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:2:0")
                   :to-event (intern "Start:2:1")
                   :lower-bound 5
                   :upper-bound 14)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:2:1")
                   :to-event (intern "Traverse:2:1")
                   :lower-bound 1
                   :upper-bound 15
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:2:1")
                   :to-event (intern "Install:2:1")
                   :lower-bound 1
                   :upper-bound 14)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:2:1")
                   :to-event (intern "Confirm:2:1")
                   :lower-bound 1
                   :upper-bound 11
                   :min-observation-delay 0
                   :max-observation-delay 7)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:2:1")
                   :to-event (intern "Install:3:1")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:2:1")
                   :to-event (intern "Start:2:2")
                   :lower-bound 9
                   :upper-bound 19)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:2:2")
                   :to-event (intern "Traverse:2:2")
                   :lower-bound 1
                   :upper-bound 19
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:2:2")
                   :to-event (intern "Install:2:2")
                   :lower-bound 1
                   :upper-bound 15)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:2:2")
                   :to-event (intern "Confirm:2:2")
                   :lower-bound 1
                   :upper-bound 10
                   :min-observation-delay 0
                   :max-observation-delay 6)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:2:2")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:3:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:3:0")
                   :to-event (intern "Traverse:3:0")
                   :lower-bound 1
                   :upper-bound 16
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:3:0")
                   :to-event (intern "Install:3:0")
                   :lower-bound 1
                   :upper-bound 14)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:3:0")
                   :to-event (intern "Confirm:3:0")
                   :lower-bound 1
                   :upper-bound 2
                   :min-observation-delay 0
                   :max-observation-delay 3)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:3:0")
                   :to-event (intern "Install:4:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:3:0")
                   :to-event (intern "Start:3:1")
                   :lower-bound 1
                   :upper-bound 8)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:3:1")
                   :to-event (intern "Traverse:3:1")
                   :lower-bound 1
                   :upper-bound 20
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:3:1")
                   :to-event (intern "Install:3:1")
                   :lower-bound 1
                   :upper-bound 16)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:3:1")
                   :to-event (intern "Confirm:3:1")
                   :lower-bound 1
                   :upper-bound 13
                   :min-observation-delay 0
                   :max-observation-delay 7)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:3:1")
                   :to-event (intern "Install:4:1")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:3:1")
                   :to-event (intern "Start:3:2")
                   :lower-bound 9
                   :upper-bound 18)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:3:2")
                   :to-event (intern "Traverse:3:2")
                   :lower-bound 1
                   :upper-bound 17
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:3:2")
                   :to-event (intern "Install:3:2")
                   :lower-bound 1
                   :upper-bound 15)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:3:2")
                   :to-event (intern "Confirm:3:2")
                   :lower-bound 1
                   :upper-bound 4
                   :min-observation-delay 0
                   :max-observation-delay 8)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:3:2")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:4:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:4:0")
                   :to-event (intern "Traverse:4:0")
                   :lower-bound 1
                   :upper-bound 20
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:4:0")
                   :to-event (intern "Install:4:0")
                   :lower-bound 1
                   :upper-bound 14)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:4:0")
                   :to-event (intern "Confirm:4:0")
                   :lower-bound 1
                   :upper-bound 8
                   :min-observation-delay 0
                   :max-observation-delay 7)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:4:0")
                   :to-event (intern "Install:5:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:4:0")
                   :to-event (intern "Start:4:1")
                   :lower-bound 2
                   :upper-bound 12)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:4:1")
                   :to-event (intern "Traverse:4:1")
                   :lower-bound 1
                   :upper-bound 17
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:4:1")
                   :to-event (intern "Install:4:1")
                   :lower-bound 1
                   :upper-bound 15)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:4:1")
                   :to-event (intern "Confirm:4:1")
                   :lower-bound 1
                   :upper-bound 13
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:4:1")
                   :to-event (intern "Install:5:1")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:4:1")
                   :to-event (intern "Start:4:2")
                   :lower-bound 1
                   :upper-bound 5)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:4:2")
                   :to-event (intern "Traverse:4:2")
                   :lower-bound 1
                   :upper-bound 16
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:4:2")
                   :to-event (intern "Install:4:2")
                   :lower-bound 1
                   :upper-bound 13)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:4:2")
                   :to-event (intern "Confirm:4:2")
                   :lower-bound 1
                   :upper-bound 11
                   :min-observation-delay 0
                   :max-observation-delay 1)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:4:2")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "ALL:START")
                   :to-event (intern "Start:5:0")
                   :lower-bound 0
                   :upper-bound +inf+)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:5:0")
                   :to-event (intern "Traverse:5:0")
                   :lower-bound 1
                   :upper-bound 12
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:5:0")
                   :to-event (intern "Install:5:0")
                   :lower-bound 1
                   :upper-bound 12)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:5:0")
                   :to-event (intern "Confirm:5:0")
                   :lower-bound 1
                   :upper-bound 8
                   :min-observation-delay 0
                   :max-observation-delay 4)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:5:0")
                   :to-event (intern "Start:5:1")
                   :lower-bound 5
                   :upper-bound 14)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:5:1")
                   :to-event (intern "Traverse:5:1")
                   :lower-bound 1
                   :upper-bound 11
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:5:1")
                   :to-event (intern "Install:5:1")
                   :lower-bound 1
                   :upper-bound 14)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:5:1")
                   :to-event (intern "Confirm:5:1")
                   :lower-bound 1
                   :upper-bound 18
                   :min-observation-delay 0
                   :max-observation-delay 9)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:5:1")
                   :to-event (intern "Start:5:2")
                   :lower-bound 10
                   :upper-bound 19)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Start:5:2")
                   :to-event (intern "Traverse:5:2")
                   :lower-bound 1
                   :upper-bound 12
                   :min-observation-delay 0
                   :max-observation-delay 0)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Traverse:5:2")
                   :to-event (intern "Install:5:2")
                   :lower-bound 1
                   :upper-bound 14)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network stnu
                   :from-event (intern "Install:5:2")
                   :to-event (intern "Confirm:5:2")
                   :lower-bound 1
                   :upper-bound 9
                   :min-observation-delay 0
                   :max-observation-delay 5)
    (make-instance 'tn:simple-temporal-constraint
                   :network stnu
                   :from-event (intern "Confirm:5:2")
                   :to-event (intern "ALL:END")
                   :lower-bound 0
                   :upper-bound +inf+)
    stnu))
