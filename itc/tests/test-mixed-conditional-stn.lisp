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

(defvar *stn* nil)

(defclass TEST20-ITC-STN (ITC-STN)
  ()
  (:documentation "test of multiple constraint types, one constraint system."))

(defmethod constraint-type-class ((constraint-system test20-ITC-STN)
                                  (constraint-type-name (eql :simple-temporal20)))

  'ITC-STC)

(deftest (test20 :itc) ()

  (let ((stn (make-instance 'TEST20-ITC-STN
                            :name 'test20
                            :start-name 'START)))

    "Similar to test20 in OP-ITC, using state variables and the same constraints."

    (new-variable stn :source 'test20
                  :name 'A :domain '(hi low) :type :conditional)

    (new-variable stn :name 'e2 :type :event :source 'test20)

    (insert-new-constraint stn :source 'test20 :type :simple-temporal20
                           :start 'start :end 'e2 :lb 6 :ub 6)

    (insert-new-constraint stn :source 'test20 :type :simple-temporal20
                           :start 'start :end 'e2 :lb 4 :ub 5 :guard '((= A hi)))

    (insert-new-constraint stn :source 'test20
                           :start 'start :end 'e2
                           :lb 0 :ub 20 :guard '((= A low)))

    ;;  (initialize! stn)
    (assign! stn 'A 'hi)
    (test
        `(nil
          ((ITC-STC :start start :end e2 :lb 4 :ub 5 :guard ((= A hi)))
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
    ;; (test-consistent-stn! stn)
    (setq *stn* stn)))

;;; FIX:
;;; o Think through how to associate variables with the component and parent constraint-systems.
(defclass TEST21A (ITC-STN)
  ((default-constraint-type-name :initform :simple-temporala))
  (:documentation "test of multiple constraint systems."))

(defmethod constraint-type-class ((constraint-system TEST21A)
                                  (constraint-type-name (eql :simple-temporala)))

  'ITC-STC)

(defclass TEST21B (ITC-STN)
  ((default-constraint-type-name :initform :simple-temporalb))
  (:documentation "test of multiple constraint systems."))

(defmethod constraint-type-class ((constraint-system TEST21B)
                                  (constraint-type-name (eql :simple-temporalb)))

  'ITC-STC)

(defclass test21-mixed (conditional-mixed-constraint-system)
  ((default-constraint-type-name :initform :simple-temporalb))
  (:documentation "test of multiple constraint systems."))

;;; FIX Test 21 fails.  Need to associate new-variable calls with component CS,
;;;     similar to constraints.
;; (deftest (test21 :itc) ()

;;   (let ((stn (make-instance 'TEST21-MIXED
;;                             :name 'TEST21
;;                             :component-specifications
;;                             `((Test21A :name Test21A :start-name STARTA)
;;                               (Test21B :name Test21B :start-name STARTB)))))

;;  "Similar to test20 in OP-ITC, using multiple component constraint systems."

;;     (new-variable stn :source 'test21
;;                   :name 'A :domain '(hi low) :type :conditional)

;;     ;; (new-variable stn :name 'e2 :type :event :source 'test21)

;;     (let ((c1 (new-constraint stn :source 'test21 :type :simple-temporala
;;                               :start 'starta :end 'e2 :lb 6 :ub 6))
;;           (c2 (new-constraint stn :source 'test21 :type :simple-temporala
;;                               :start 'starta :end 'e2 :lb 4 :ub 7 :guard '((= A hi))))
;;           (c3 (new-constraint stn :source 'test21 :type :simple-temporala
;;                               :start 'starta :end 'e2 :lb 0 :ub 20 :guard '((= A low))))

;;           (c4 (new-constraint stn :source 'test21 :type :simple-temporalb
;;                               :start 'startb :end 'e2 :lb 10 :ub 10))
;;           (c5 (new-constraint stn :source 'test21 :type :simple-temporalb
;;                               :start 'startb :end 'e2 :lb 8 :ub 9 :guard '((= A hi))))
;;           (c6 (new-constraint stn :source 'test21 :type :simple-temporalb
;;                               :start 'startb :end 'e2 :lb 5 :ub 25 :guard '((= A low)))))

;;       (insert-constraint stn c1)
;;       (insert-constraint stn c2)
;;       (insert-constraint stn c3)

;;       (insert-constraint stn c4)
;;       (insert-constraint stn c5)
;;       (insert-constraint stn c6)

;;       ;;  (initialize! stn)
;;       (assign! stn 'A 'hi)
;;       (test
;;           `(nil
;;             ((ITC-STC :start startb :end e2 :lb 8 :ub 9 :guard ((= A hi)))
;;              (ITC-STC :start startb :end e2 :lb 10 :ub 10 :guard ,+true+)))
;;         (check-consistent? stn)

;;         :multiple-values t
;;         :test #'equal-consistent?-conflict-result
;;         :fail-info " c4: (startb,E2) for [10,10], ~
;;                      c5: A=hi -> (startb,E2) for [8,9], ~
;;                      c6: A=low -> (startb,E2) for [5,25], ~
;;                          and SEPARATELY ~
;;                      c1: (start,E2) for [6,6], ~
;;                      c2: A=hi -> (starta,E2) for [4,7], ~
;;                      c3: A=low -> (starta,E2) for [0,20], ~
;;                          A=hi
;;                -> Inconsistent, (c4,c5): expected ~a, got ~a.")
;;       ;; (print-stn! stn)
;;       ;; (test-consistent-stn! stn)

;;       (unassign! stn 'A 'hi)
;;       (assign! stn 'A 'low)
;;       (test
;;           `(T nil)
;;         (check-consistent? stn)

;;         :multiple-values t
;;         :test #'equal-consistent?-conflict-result
;;         :fail-info " c4: (startb,E2) for [10,10], ~
;;                      c5: A=hi -> (startb,E2) for [8,9], ~
;;                      c6: A=low -> (startb,E2) for [5,25], ~
;;                          and SEPARATELY ~
;;                      c1: (start,E2) for [6,6], ~
;;                      c2: A=hi -> (starta,E2) for [4,7], ~
;;                      c3: A=low -> (starta,E2) for [0,20], ~
;;                          A=low
;;                -> Consistent, nil: expected ~a, got ~a.")
;;       ;; (print-stn! stn)
;;       ;; (test-consistent-stn! stn)
;;       (setq *stn* stn))))

;;; Fix:
;;; o Some how two startb events are being created for system Test22B.
;;;   Looks like the constraint is not indexing to the same event, as the start event.
;; (deftest (test22 :itc) ()

;;   ;; Simplest subset of test21 constraints.  Two component systems.
;;   ;; Inconsistent constraints in second component.
;;   (let ((stn (make-instance 'TEST21-MIXED
;;                             :name 'TEST22
;;                             :component-specifications
;;                             `((Test21A :name Test22A :start-name STARTA)
;;                               (Test21B :name Test22B :start-name STARTB)))))

;;     (new-variable stn :source 'test22
;;                   :name 'A :domain '(hi low) :type :conditional)

;;     ;; (new-variable stn :name 'e2 :type :event :source 'test22)

;;     (let ((c4 (new-constraint stn :source 'test22 :type :simple-temporalb
;;                               :start 'startb :end 'e2 :lb 10 :ub 10))
;;           (c5 (new-constraint stn :source 'test22 :type :simple-temporalb
;;                               :start 'startb :end 'e2 :lb 8 :ub 9 :guard '((= A hi)))))

;;       (insert-constraint stn c4)
;;       (insert-constraint stn c5)

;;       (assign! stn 'A 'hi)

;;       (test
;;           `(nil
;;             ((ITC-STC :start startb :end e2 :lb 8 :ub 9 :guard ((= A hi)))
;;              (ITC-STC :start startb :end e2 :lb 10 :ub 10 :guard ,+true+)))

;;         (check-consistent? stn)

;;         :multiple-values t
;;         :test #'equal-consistent?-conflict-result
;;         :fail-info " c4: (startb,E2) for [10,10], ~
;;                      c5: A=hi -> (startb,E2) for [8,9], ~
;;                -> Inconsistent, (c4,c5): expected ~a, got ~a.")
;;       ;; (print-stn! stn)
;;       (setq *stn* stn))))

(deftest (test23 :itc) ()

  ;; Simplest subset of test21 constraints, no subcomponent systems.
  ;; Uses test class.
  (let ((stn (make-instance 'TEST21B
                            :name 'TEST23
                            :start-name 'START)))

    (new-variable stn :source 'test23
                  :name 'A :domain '(hi low) :type :conditional)

    (new-variable stn :name 'e2 :type :event :source 'test23)

    (let ((c4 (new-constraint stn :source 'test23 :type :simple-temporalb
                              :start 'start :end 'e2 :lb 10 :ub 10))
          (c5 (new-constraint stn :source 'test23 :type :simple-temporalb
                              :start 'start :end 'e2 :lb 8 :ub 9 :guard '((= A hi)))))

      (insert-constraint stn c4)
      (insert-constraint stn c5)

      (assign! stn 'A 'hi)

      (test
          `(nil
            ((ITC-STC :start start :end e2 :lb 8 :ub 9 :guard ((= A hi)))
             (ITC-STC :start start :end e2 :lb 10 :ub 10 :guard ,+true+)))

        (check-consistent? stn)

        :multiple-values t
        :test #'equal-consistent?-conflict-result
        :fail-info " c4: (start,E2) for [10,10], ~
                     c5: A=hi -> (start,E2) for [8,9], ~
               -> Inconsistent, (c4,c5): expected ~a, got ~a.")
      (setq *stn* stn))))

(deftest (test24 :itc) ()

  ;; Simplest subset of test21 constraints.  No subcomponent systems.
  ;; Uses standard Itc-stn class.
  (let ((stn (make-instance 'itc-stn
                            :name 'TEST24
                            :start-name 'START)))

    (new-variable stn :source 'test24
                  :name 'A :domain '(hi low) :type :conditional)

    (new-variable stn :name 'e2 :type :event :source 'test24)

    (let ((c4 (new-constraint stn :source 'test24 :type :simple-temporal
                              :start 'start :end 'e2 :lb 10 :ub 10))
          (c5 (new-constraint stn :source 'test24 :type :simple-temporal
                              :start 'start :end 'e2 :lb 8 :ub 9 :guard '((= A hi)))))

      (insert-constraint stn c4)
      (insert-constraint stn c5)

      (assign! stn 'A 'hi)

      (test
          `(nil
            ((ITC-STC :start start :end e2 :lb 8 :ub 9 :guard ((= A hi)))
             (ITC-STC :start start :end e2 :lb 10 :ub 10 :guard ,+true+)))

        (check-consistent? stn)

        :multiple-values t
        :test #'equal-consistent?-conflict-result
        :fail-info " c4: (start,E2) for [10,10], ~
                     c5: A=hi -> (start,E2) for [8,9], ~
               -> Inconsistent, (c4,c5): expected ~a, got ~a.")

      (setq *stn* stn))))
