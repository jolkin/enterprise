(in-package #:rubato/tests/solvers)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; STNU TEST STATE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *test-stnu* nil)
(defvar *expected-conflict* nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; SCENARIO FRAMEWORK
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *scenario-state* nil)
(defvar *scenario-predecessors* (make-hash-table :test #'eql))
(defvar *scenario-bodies* (make-hash-table :test #'eql))

(defmacro def-scenario (name (&key predecessor) &body body)
  `(progn
     (setf (gethash ',name *scenario-predecessors*) ',predecessor)
     (setf (gethash ',name *scenario-bodies*) (lambda () ,@body))))

(defun make-scenario (name)
  (let ((predecessor (gethash name *scenario-predecessors*))
        (body (gethash name *scenario-bodies*)))
    (unless (or (null predecessor)
                (eql predecessor *scenario-state*))
      (make-scenario predecessor))
    (funcall body)
    (setf *scenario-state* name)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; STRONG CONTROLLABILITY SCENARIOS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-scenario strong/simple-1 (:predecessor nil)
  (setf *test-stnu* (make-simple-temporal-network-with-uncertainty
                     'strong/simple))
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e1 :to-event 'e2
                 :lower-bound 20 :upper-bound 30
                 :id 'activity)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e2 :to-event 'e3
                 :lower-bound 30 :upper-bound 40
                 :id 'wait)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e1 :to-event 'e3
                 :lower-bound 0 :upper-bound 60
                 :id 'time-limit)
  (setf *expected-conflict* nil))

(def-scenario strong/simple-2 (:predecessor strong/simple-1)
  (with-temporal-constraints (activity wait time-limit) *test-stnu*
    (setf (lower-bound wait) 35
          (upper-bound wait) 50)
    (setf *expected-conflict* `(:edges ((,time-limit :ub :+ 60)
                                        (,wait :lb :- -35)
                                        (,activity :ub :- -30))
                                :weight -5))))

(def-scenario strong/simple-3 (:predecessor strong/simple-2)
  (with-temporal-constraints (activity wait) *test-stnu*
    (setf (lower-bound wait) 25
          (upper-bound wait) 30)
    (setf *expected-conflict* `(:edges ((,activity :lb :+ 20)
                                        (,wait :ub :+ 30)
                                        (,wait :lb :- -25)
                                        (,activity :ub :- -30))
                                :weight -5))))

(def-scenario strong/cross-thread-1 (:predecessor nil)
  (setf *test-stnu* (make-simple-temporal-network-with-uncertainty
                     'strong/cross-thread))

  ;; Make thread 1.
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e11 :to-event 'e12
                 :lower-bound 0 :upper-bound 50
                 :id 't1-act1)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e12 :to-event 'e13
                 :lower-bound 0 :upper-bound +inf+
                 :id 't1-wait1)
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e13 :to-event 'e14
                 :lower-bound 0 :upper-bound 50
                 :id 't1-act2)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e14 :to-event 'e15
                 :lower-bound 0 :upper-bound +inf+
                 :id 't1-wait2)

  ;; Make thread 2.
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e21 :to-event 'e22
                 :lower-bound 0 :upper-bound 50
                 :id 't2-act1)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e22 :to-event 'e23
                 :lower-bound 0 :upper-bound +inf+
                 :id 't2-wait1)
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e23 :to-event 'e24
                 :lower-bound 0 :upper-bound 50
                 :id 't2-act2)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e24 :to-event 'e25
                 :lower-bound 0 :upper-bound +inf+
                 :id 't2-wait2)

  ;; Link threads in parallel.
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'start :to-event 'e11
                 :lower-bound 0 :upper-bound 0
                 :id 'begin-t1)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'start :to-event 'e21
                 :lower-bound 0 :upper-bound 0
                 :id 'begin-t2)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e15 :to-event 'end
                 :lower-bound 0 :upper-bound 0
                 :id 'finish-t1)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e25 :to-event 'end
                 :lower-bound 0 :upper-bound 0
                 :id 'finish-t2)

  ;; Make cross-thread constraint.
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e13 :to-event 'e24
                 :lower-bound -25 :upper-bound 25
                 :id 'cross)

  (setf *expected-conflict* nil))

(def-scenario strong/cross-thread-2 (:predecessor strong/cross-thread-1)
  (with-temporal-constraints (begin-t1 t1-act1 t1-wait1 cross
                              begin-t2 t2-act1 t2-wait1 t2-act2)
      *test-stnu*
    (setf (upper-bound t1-wait1) 50
          (upper-bound t2-wait1) 50)
    (setf *expected-conflict* `(:edges ((,begin-t1 :ub :+ 0)
                                        (,t1-act1 :lb :+ 0)
                                        (,t1-wait1 :ub :+ 50)
                                        (,cross :ub :+ 25)
                                        (,t2-act2 :ub :- -50)
                                        (,t2-wait1 :lb :- 0)
                                        (,t2-act1 :ub :- -50)
                                        (,begin-t2 :lb :- 0))
                                :weight -25))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; DYNAMIC CONTROLLABILITY SCENARIOS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-scenario dynamic/simple-deadline-1 (:predecessor nil)
  (setf *test-stnu* (make-simple-temporal-network-with-uncertainty
                     'dynamic/simple-deadline))
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e1 :to-event 'e2
                 :lower-bound 20 :upper-bound 30
                 :id 'activity)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e2 :to-event 'e3
                 :lower-bound 30 :upper-bound 35
                 :id 'wait)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e1 :to-event 'e3
                 :lower-bound 0 :upper-bound 50
                 :id 'deadline)
  (with-temporal-constraints (activity wait deadline) *test-stnu*
    (setf *expected-conflict* `(:edges ((,deadline :ub :+ 50)
                                        (,wait :lb :- -30)
                                        (,activity :ub :- -30)
                                        (,activity :lb :+ 20)
                                        (,activity :lb :- -20))
                                :weight -10
                                :extensions ()))))

(def-scenario dynamic/simple-deadline-2 (:predecessor dynamic/simple-deadline-1)
  (with-temporal-constraints (wait) *test-stnu*
    (setf (lower-bound wait) 15
          (upper-bound wait) 20)
    (setf *expected-conflict* nil)))

(def-scenario dynamic/two-activities-1 (:predecessor nil)
  (setf *test-stnu* (make-simple-temporal-network-with-uncertainty
                     'dynamic/two-activities))
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e1 :to-event 'e2
                 :lower-bound 1 :upper-bound 10
                 :id 'activity1)
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e1 :to-event 'e3
                 :lower-bound 1 :upper-bound 8
                 :id 'activity2)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e3 :to-event 'e2
                 :lower-bound 1 :upper-bound 2
                 :id 'coordination)
  (with-temporal-constraints (activity1 coordination) *test-stnu*
    (setf *expected-conflict* `(:edges ((,activity1 :lb :+ 1)
                                        (,coordination :lb :- -1)
                                        (,coordination :ub :+ 2)
                                        (,activity1 :ub :- -10))
                                :weight -8
                                :extensions
                                ((:edges ((,coordination :lb :- -1))
                                  :weight -1))))))

(def-scenario dynamic/two-activities-2 (:predecessor dynamic/two-activities-1)
  (with-temporal-constraints (activity1 activity2 coordination) *test-stnu*
    (setf (lower-bound activity1) 0
          (lower-bound activity2) 0
          (lower-bound coordination) 0)
    (setf *expected-conflict* `(:edges ((,activity1 :lb :+ 0)
                                        (,coordination :lb :- 0)
                                        (,activity2 :ub :- -8)
                                        (,activity2 :lb :+ 0)
                                        (,coordination :ub :+ 2)
                                        (,activity1 :ub :- -10))
                                :weight -16
                                :extensions
                                ((:edges ((,coordination :lb :- 0)
                                          (,activity2 :ub :- -8))
                                  :weight -8)
                                 (:edges ((,coordination :ub :+ 2)
                                          (,activity1 :ub :- -10))
                                  :weight -8))))))

(def-scenario dynamic/two-activities-3 (:predecessor dynamic/two-activities-2)
  (with-temporal-constraints (activity1 activity2) *test-stnu*
    (setf (lower-bound activity1) 8
          (upper-bound activity1) 9
          (lower-bound activity2) 7
          (upper-bound activity2) 8)
    (setf *expected-conflict* nil)))

(def-scenario dynamic/non-simple-srnc-1 (:predecessor nil)
  (setf *test-stnu* (make-simple-temporal-network-with-uncertainty
                     'dynamic/non-simple-srnc))
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e1 :to-event 'e2
                 :lower-bound 0 :upper-bound 2
                 :id 'activity1)
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'e3 :to-event 'e4
                 :lower-bound 0 :upper-bound 3
                 :id 'activity2)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e4 :to-event 'e2
                 :lower-bound -1 :upper-bound 3
                 :id 'coordination)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'e5 :to-event 'e2
                 :lower-bound 2 :upper-bound 4
                 :id 'separation)
  (with-temporal-constraints (activity1 activity2 coordination separation)
      *test-stnu*
    (setf *expected-conflict* `(:edges ((,activity1 :lb :+ 0)
                                        (,coordination :lb :- 1)
                                        (,activity2 :ub :- -3)
                                        (,activity2 :lb :+ 0)
                                        (,coordination :ub :+ 3)
                                        (,activity1 :ub :- -2)
                                        (,activity1 :lb :+ 0)
                                        (,separation :lb :- -2)
                                        (,separation :ub :+ 4)
                                        (,activity1 :ub :- -2))
                                :weight -1
                                :extensions
                                ((:edges ((,coordination :lb :- 1)
                                          (,activity2 :ub :- -3))
                                  :weight -2)
                                 (:edges ((,separation :lb :- -2))
                                  :weight -2)
                                 (:edges ((,coordination :ub :+ 3)
                                          (,activity1 :ub :- -2)
                                          (,activity1 :lb :+ 0)
                                          (,separation :lb :- -2))
                                  :weight -1))))))

(def-scenario dynamic/two-rovers-1 (:predecessor nil)
  (setf *test-stnu* (make-simple-temporal-network-with-uncertainty
                     'dynamic/two-rovers))
  ;; Rover 1.
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'start :to-event 'loc1
                 :lower-bound 1 :upper-bound 2
                 :id 'r1-trav1)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'loc1 :to-event 'loc3
                 :lower-bound 1 :upper-bound 2
                 :id 'r1-trav3)
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'loc3 :to-event 'loc3end
                 :lower-bound 2 :upper-bound 6
                 :id 'r1-search3)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'loc3end :to-event 'loc5
                 :lower-bound 2 :upper-bound 17
                 :id 'r1-trav5)
  ;; Rover 2.
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'start :to-event 'loc2
                 :lower-bound 3 :upper-bound 6
                 :id 'r2-trav2)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'loc2 :to-event 'loc4
                 :lower-bound 1 :upper-bound 11
                 :id 'r2-trav4)
  (make-instance 'simple-contingent-temporal-constraint :network *test-stnu*
                 :from-event 'loc4 :to-event 'loc4end
                 :lower-bound 2 :upper-bound 4
                 :id 'r2-search4)
  (make-instance 'simple-temporal-constraint :network *test-stnu*
                 :from-event 'loc4end :to-event 'loc5
                 :lower-bound 1 :upper-bound 5
                 :id 'r2-trav5)
  ;; STNU is DC.
  (setf *expected-conflict* nil))

(def-scenario dynamic/two-rovers-2 (:predecessor dynamic/two-rovers-1)
  (with-temporal-constraints (r1-trav1 r1-trav3 r1-search3 r1-trav5
                              r2-trav2 r2-trav4 r2-search4 r2-trav5)
      *test-stnu*
    (setf (lower-bound r2-trav2) 1
          (upper-bound r2-trav2) 1
          (lower-bound r2-trav4) 1
          (upper-bound r2-trav4) 1)
    (setf *expected-conflict* `(:edges ((,r2-trav2 :ub :+ 1)
                                        (,r2-trav4 :ub :+ 1)
                                        (,r2-search4 :lb :+ 2)
                                        (,r2-trav5 :ub :+ 5)
                                        (,r1-trav5 :lb :- -2)
                                        (,r1-search3 :ub :- -6)
                                        (,r1-search3 :lb :+ 2)
                                        (,r1-search3 :lb :- -2)
                                        (,r1-trav3 :lb :- -1)
                                        (,r1-trav1 :lb :- -1))
                                :weight -1
                                :extensions
                                ((:edges ((,r2-trav5 :ub :+ 5)
                                          (,r1-trav5 :lb :- -2)
                                          (,r1-search3 :ub :- -6))
                                  :weight -3))))))
