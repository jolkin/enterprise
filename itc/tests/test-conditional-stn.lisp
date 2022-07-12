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


;;; ***********************************************************************
;;;
;;;                Testing Incremental Temporal Consistency
;;;
;;; ***********************************************************************

;;; ***********************************************************************
;;;
;;;                Test Utilities
;;;
;;; ***********************************************************************

(defun test-consistent-stn! (stn)
  (multiple-value-bind (consistent? conflict)
      (check-consistent? stn)
    (if consistent?
        (format t "~% Test returns consistent.")
      (format t "~% Test returns inconsistent, with conflict = ~a"
              conflict))))


;;; ***********************************************************************
;;;
;;;                ITC Tests
;;;
;;; ***********************************************************************

(deftest-suite :ITC)
;; NOTE: before   )
  ;; (log-ITC-statistics)
    ;; (stop-and-print-ITC-statistics)

(defvar *stn* nil "For testing")
(defvar *c1* nil "For testing")
(defvar *c2* nil "For testing")
(defvar *c3* nil "For testing")

(deftest (test1 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name 'test1
                            :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test1)
    (new-variable stn :name 'e2 :type :event :source 'test1)
    (new-variable stn :name 'e3 :type :event :source 'test1)

    (insert-new-constraint stn :source 'test1
                           :start 'start :end 'e1 :lb 0 :ub 0)
    (insert-new-constraint stn :source 'test1
                           :start 'e1 :end 'e2 :lb 4 :ub 5)
    (insert-new-constraint stn :source 'test1
                           :start 'e2 :end 'e3 :lb 4 :ub 5)

    (let ((c2 (insert-new-constraint stn :start 'e1 :end 'e3 :lb 4 :ub 5))
          (c3 (new-constraint stn :start 'e1 :end 'e3 :lb 0 :ub 20)))

      (setq *stn* stn *c2* c2 *c3* c3)

      (initialize! stn)

      (test
          `(nil
            ((ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+)
             (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
             (ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)))

        (check-consistent? stn)

        :multiple-values t
        :test #'equal-consistent?-conflict-result
        :fail-info "((START,E1) for [0,0],(E1,E3) for [4,5], (E2,E3) for [4,5], ~
                   (E1,E2) for [4,5]) -> Inconsistent. Conflict includes all STCs but first. Expected ~a, got ~a.")

      (insert-constraint stn c3)
      (remove-constraint stn c2)

      (test
          `(t nil)
        (check-consistent? stn)

        :multiple-values t
        :test #'equal-consistent?-conflict-result
        :fail-info "((E1,E3) for [0,20], (E2,E3) for [4,5], (E1,E2) for [4,5]) ~
               -> Consistent: expected ~a, got ~a."))))

;;;        e1 - e3
;;; start / \ /   \  end
;;;       \ / \   /
;;;        e2 - e4

(deftest (test2 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name  'test2
                            :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test2)
    (new-variable stn :name 'e2 :type :event :source 'test2)
    (new-variable stn :name 'e3 :type :event :source 'test2)
    (new-variable stn :name 'e4 :type :event :source 'test2)
    (new-variable stn :name 'end :type :event :source 'test2)

    (insert-new-constraint stn :source 'test2
                           :start 'start :end 'e1 :lb 3 :ub 4)
    (insert-new-constraint stn :source 'test2
                           :start 'e1 :end 'e3 :lb 4 :ub 5)
    (insert-new-constraint stn :source 'test2
                           :start 'e3 :end 'end :lb 5 :ub 6)
    (insert-new-constraint stn :source 'test2
                           :start 'start :end 'e2 :lb 0 :ub 3)
    (insert-new-constraint stn :source 'test2
                           :start 'e2 :end 'e4 :lb 3 :ub 4)

    (let ((c2 (insert-new-constraint stn :source 'test2 :start 'e4 :end 'end :lb 3 :ub 4))
          (c3 (new-constraint stn :start 'e2 :end 'e3 :lb 3 :ub 4)))
      (initialize! stn)

      (test
          `(nil
            ((ITC-STC :start start :end e2 :lb 0 :ub 3 :guard ,+true+)
             (ITC-STC :start e2 :end e4 :lb 3 :ub 4 :guard ,+true+)
             (ITC-STC :start e4 :end end :lb 3 :ub 4 :guard ,+true+)
             (ITC-STC :start e3 :end end :lb 5 :ub 6 :guard ,+true+)
             (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+)
             (ITC-STC :start start :end e1 :lb 3 :ub 4 :guard ,+true+)))
        (check-consistent? stn)

        :multiple-values t
        :test #'equal-consistent?-conflict-result
        :fail-info "((start,E2) for [0,3], ~
                    (E2,E4) for [3,4], ~
                    (E4,END) for [3,4]) ~
                    (E3,END) for [5,6]) ~
                    (E1,E3) for [4,5], ~
                    (START,E1) for [3,4], ~
               -> Inconsistent, all STCs: expected ~a, got ~a.")
      ;; (test-consistent-stn! stn)
      ;; (print-stn! stn)

      (remove-constraint stn c2)
      ;; (test
      ;;  `(T nil)
      ;;  (check-consistent? stn)

      ;;  :multiple-values t
      ;;  :test #'equal-consistent?-conflict-result
      ;;  :fail-info "((start,E2) for [0,3], ~
      ;;               (E2,E4) for [3,4], ~
      ;;               (E3,END) for [5,6]) ~
      ;;               (E1,E3) for [4,5], ~
      ;;               (START,E1) for [3,4], ~
      ;;          -> Consistent, nil: expected ~a, got ~a.")

      ;; (test-consistent-stn! stn)
      ;; (print-stn! stn)

      (insert-constraint stn c3)
      (test
          `(T nil)
        (check-consistent? stn)

        :multiple-values t
        :test #'equal-consistent?-conflict-result
        :fail-info "((start,E2) for [0,3], ~
                    (E2,E4) for [3,4], ~
                    (E4,END) for [3,4]) ~
                    (E3,END) for [5,6]) ~
                    (E1,E3) for [4,5], ~
                    (START,E1) for [3,4], ~
                    (E2,E3) for [3,4], ~
               -> Consistent, nil: expected ~a, got ~a."))))
;; NOTE: before   )))
 ;; (test-consistent-stn! stn)
      ;; (print-stn! stn)

(deftest (test3 :itc) ()

  "Same as Test 1, but with guards."

  (let ((stn (make-instance 'ITC-STN :name  'test3
                            :start-name 'START)))

    (new-variable stn :name 'A :domain '(A1 A2)
                  :type :conditional :source 'test3)

    (new-variable stn :name 'e1 :type :event :source 'test3)
    (new-variable stn :name 'e2 :type :event :source 'test3)
    (new-variable stn :name 'e3 :type :event :source 'test3)

    (insert-new-constraint stn :source 'test3
                           :start 'start :end 'e1 :lb 0 :ub 0)
    (insert-new-constraint stn :source 'test3
                           :start 'e1 :end 'e2 :lb 4 :ub 5)
    (insert-new-constraint stn :source 'test3
                           :start 'e2 :end 'e3 :lb 4 :ub 5)

    (insert-new-constraint stn :source 'test3
                           :start 'e1 :end 'e3 :lb 4 :ub 5
                           :guard '((= A A1)))
    (insert-new-constraint stn :source 'test3
                           :start 'e1 :end 'e3 :lb 0 :ub 20
                           :guard '((= A A2)))

    (initialize! stn)
    ;; (format t "~2%Assign A = a1")
    (assign! stn 'A 'A1)
    (test
        `(nil
          ((ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ((= A A1)))
           (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
           (ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)))
      (check-consistent? stn)

      :multiple-values t
      :test #'equal-consistent?-conflict-result
      :fail-info "c1: (start,E1) for [0,0]; ~
                  c2: (E1,E2) for [4,5]; ~
                  c3: (E2,E3) for [4,5]; ~
                  c4: A=A1 -> (E1,E3) for [4,5];, ~
                  c5: A=A2 -> (E1,E3) for [0,20],; ~
                  c6: A=A1 ~
               -> Inconsistent, conflict {c2,c3,c4}: expected ~a, got ~a.")
    ;;  (test-consistent-stn! stn)
    ;;  (print-stn! stn)

    (unassign! stn 'A 'A1)
    (assign! stn 'A 'A2)

    ;;  (format t "~2%Unassign A = a1, assign A = a2")

    (test
        `(T nil)
      (check-consistent? stn)

      :multiple-values t
      :test #'equal-consistent?-conflict-result
      :fail-info "c1: (start,E1) for [0,0]; ~
                  c2: (E1,E2) for [4,5]; ~
                  c3: (E2,E3) for [4,5]; ~
                  c4: A=A1 -> (E1,E3) for [4,5];, ~
                  c5: A=A2 -> (E1,E3) for [0,20],; ~
                  c6: A=A2 ~
               -> Consistent, nil: expected ~a, got ~a.")))
;; NOTE: before ))
;;  (test-consistent-stn! stn)
;;  (print-stn! stn)

(deftest (test4 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name  'test4
                            :start-name 'START)))

    (new-variable stn :source 'test4
                  :name 'A :domain '(A1 A2) :type :conditional)

    (new-variable stn :name 'e1 :type :event :source 'test4)
    (new-variable stn :name 'e2 :type :event :source 'test4)
    (new-variable stn :name 'e3 :type :event :source 'test4)
    (new-variable stn :name 'e4 :type :event :source 'test4)
    (new-variable stn :name 'end :type :event :source 'test4)

    (insert-new-constraint stn :source 'test4
                           :start 'start :end 'e1 :lb 3 :ub 4)
    (insert-new-constraint stn :source 'test4
                           :start 'e1 :end 'e3 :lb 4 :ub 5)
    (insert-new-constraint stn :source 'test4
                           :start 'e3 :end 'end :lb 5 :ub 6)
    (insert-new-constraint stn :source 'test4
                           :start 'start :end 'e2 :lb 0 :ub 3)
    (insert-new-constraint stn :source 'test4
                           :start 'e2 :end 'e4 :lb 3 :ub 4)

    (insert-new-constraint stn :source 'test4
                           :start 'e4 :end 'end :lb 3 :ub 4 :guard '((= A A1)))
    (insert-new-constraint stn :source 'test4
                           :start 'e2 :end 'e3 :lb 3 :ub 4 :guard '((= A A2)))

    (initialize! stn)

    ;;  (format t "~2%Assign A = a1")
    (assign! stn 'A 'A1)

    (test
        `(nil
          ((ITC-STC :start start :end e2 :lb 0 :ub 3 :guard ,+true+)
           (ITC-STC :start e2 :end e4 :lb 3 :ub 4 :guard ,+true+)
           (ITC-STC :start e4 :end end :lb 3 :ub 4 :guard ((= A A1)))
           (ITC-STC :start e3 :end end :lb 5 :ub 6 :guard ,+true+)
           (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+)
           (ITC-STC :start start :end e1 :lb 3 :ub 4 :guard ,+true+)))
      (check-consistent? stn)

      :multiple-values t
      :test #'equal-consistent?-conflict-result
      :fail-info "((start,E1) for [3,4], ~
                    (E1,E3) for [4,5], ~
                    (E3,End) for [5,6], ~
                    (start,E2) for [0,3]) ~
                    (E2,e4) for [3,4]) ~
                    A=A1 -> (E4,End) for [3,4]) ~
                    A=A2 -> (E2,E3) for [3,4], ~
                    A=A1
               -> Inconsistent, All STCs except last: expected ~a, got ~a.")
    ;;  (test-consistent-stn! stn)
    ;;  (print-stn! stn)

    ;;  (format t "~2%Unassign A = a1")
    (unassign! stn 'A 'A1)
    (test
        `(T nil)
      (check-consistent? stn)

      :multiple-values t
      :test #'equal-consistent?-conflict-result
      :fail-info "((start,E1) for [3,4], ~
                    (E1,E3) for [4,5], ~
                    (E3,End) for [5,6], ~
                    (start,E2) for [0,3]) ~
                    (E2,e4) for [3,4]) ~
                    A=A1 -> (E4,End) for [3,4]) ~
                    A=A2 -> (E2,E3) for [3,4]
               -> Consistent, nil: expected ~a, got ~a.")
    ;;  (test-consistent-stn! stn)
    ;;  (print-stn! stn)

    ;;  (format t "~2% assign A = a2")
    (assign! stn 'A 'A2)
    (test
        `(T nil)
      (check-consistent? stn)

      :multiple-values t
      :test #'equal-consistent?-conflict-result
      :fail-info "((start,E1) for [3,4], ~
                    (E1,E3) for [4,5], ~
                    (E3,End) for [5,6], ~
                    (start,E2) for [0,3]) ~
                    (E2,e4) for [3,4]) ~
                    A=A1 -> (E4,End) for [3,4]) ~
                    A=A2 -> (E2,E3) for [3,4]
                    A=A2
               -> Consistent, nil: expected ~a, got ~a.")))
;; NOTE: before ))
 ;; (test-consistent-stn! stn)
    ;;  (print-stn! stn)

(deftest (test5 :itc) ()

  "Similar to test20 in opitc, but no state variables."

  (let ((stn (make-instance 'ITC-STN :name  'test5
                            :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test5)
    (new-variable stn :name 'e2 :type :event :source 'test5)

    (insert-new-constraint stn :source 'test5
                           :start 'start :end 'e2 :lb 6 :ub 6)

    (let ((c2 (insert-new-constraint stn :source 'test5
                                     :start 'start :end 'e2 :lb 4 :ub 5))
          (c3 (new-constraint stn :source 'test5
                              :start 'start :end 'e2 :lb 0 :ub 20)))

      (initialize! stn)
      (test
          `(nil
            (
             (ITC-STC :start start :end e2 :lb 4 :ub 5 :guard ,+true+)
             (ITC-STC :start start :end e2 :lb 6 :ub 6 :guard ,+true+)))
        (check-consistent? stn)

        :multiple-values t
        :test #'equal-consistent?-conflict-result
        :fail-info "((start,E2) for [4,5], ~
                      (start,E2) for [6,6], ~
                    A=A1
               -> Inconsistent, All STCs: expected ~a, got ~a.")
      ;;      (print-stn! stn)
      ;;      (test-consistent-stn! stn)

      (insert-constraint stn c3)
      (remove-constraint stn c2)

      (test
          `(T nil)
        (check-consistent? stn)

        :multiple-values t
        :test #'equal-consistent?-conflict-result
        :fail-info "((start,E2) for [4,5], ~
                      (start,E2) for [0,20], ~
                    A=A1
               -> Consistent, nil: expected ~a, got ~a."))))
;; NOTE: before  )))
;;   (print-stn! stn)
;;    (test-consistent-stn! stn)

(deftest (test6 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name 'test6
                            :start-name 'START)))

    "Similar to test20 in OPITC, using state variables."

    (new-variable stn :source 'test6
                  :name 'A :domain '(hi low) :type :conditional)

    (new-variable stn :name 'e1 :type :event :source 'test6)
    (new-variable stn :name 'e2 :type :event :source 'test6)

    (insert-new-constraint stn :source 'test6
                           :start 'start :end 'e2 :lb 6 :ub 6)

    (insert-new-constraint stn :source 'test6
                           :start 'start :end 'e2 :lb 4 :ub 5 :guard '((= A hi)))

    (insert-new-constraint stn :source 'test6
                           :start 'start :end 'e2
                           :lb 0 :ub 20 :guard '((= A low)))

    ;;  (initialize! stn)
    (assign! stn 'A 'hi)
    (test
        `(nil
          (
           (ITC-STC :start start :end e2 :lb 4 :ub 5 :guard ((= A hi)))
           (ITC-STC :start start :end e2 :lb 6 :ub 6 :guard ,+true+)))
      (check-consistent? stn)

      :multiple-values t
      :test #'equal-consistent?-conflict-result
      :fail-info "((start,E2) for [4,5], ~
                   A=hi -> (start,E2) for [6,6], ~
                   A=low -> (start,E2) for [0,20], ~
                   A=hi
               -> Inconsistent, First two STCs: expected ~a, got ~a.")
    ;;  (print-stn! stn)
    ;;  (test-consistent-stn! stn)

    (unassign! stn 'A 'hi)
    (assign! stn 'A 'low)
    (test
        `(T nil )
      (check-consistent? stn)

      :multiple-values t
      :test #'equal-consistent?-conflict-result
      :fail-info "((start,E2) for [4,5], ~
                   A=hi -> (start,E2) for [6,6], ~
                   A=low -> (start,E2) for [0,20], ~
                   A=low
               -> Consistent, nil: expected ~a, got ~a.")
    ;; (print-stn! stn)
    ;;  (test-consistent-stn! stn)
    nil))


(deftest (test7 :itc) ()

  ;; Test the modify-constraint function.

  ;; Note: Source was labeled test40-1, and test was test7 in test-stn.lisp

  (let ((stn (make-instance 'ITC-STN :name 'test7 :start-name 'start)))

    (new-variable stn :name 'e1 :type :event :source 'test7)
    (new-variable stn :name 'e2 :type :event :source 'test7)
    (new-variable stn :name 'e3 :type :event :source 'test7)

    (let ((aa (insert-new-constraint stn :source 'test7
                                     :start 'start :end 'e1 :lb 0 :ub 0))

          (ab (insert-new-constraint stn :source 'test7
                                     :start 'e1 :end 'e2 :lb 5 :ub 10))

          (bc (insert-new-constraint stn :source 'test7
                                     :start 'e2 :end 'e3 :lb 5 :ub 10))

          (ac (insert-new-constraint stn :source 'test7
                                     :start 'e1 :end 'e3 :lb 10 :ub 10)))

      (declare (ignore AA AB AC BC))

      ;; (test t (check-consistent? stn :initialize? t))
      (print-stn! stn)
      (apsp-floyd-warshall! stn)
      ;; (update-stn-constraints! stn)

      (print-stn! stn)

      ;; (modify-constraint! cb 4 5 stn)

      ;; (test nil (check-consistent? stn))

      ;; (modify-constraint! cb 1 1000 stn)

      ;; (test t (check-consistent? stn))

      ;; (modify-constraint! cd 3 4 stn)

      ;; (print-stn! stn)

      ;; (test nil (check-consistent? stn))

      ;; (modify-constraint! cb 10 11.11 stn)
      ;; (test nil (check-consistent? stn))
      nil)))
