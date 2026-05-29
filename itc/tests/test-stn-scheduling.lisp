(in-package :ITC)

;;; FIX:
;;; o BCW 3/30/15 These test functions test a system that implements a simpler version
;;;   of Muscettola and Morris' STN compilation and (dynamic) scheduling algorithms,
;;;   implemented by Patrick Conrad.

;;;   Unfortunately the implementation directly modifies class STN, rather than
;;;   creating a subclass of STN.  As a result, it interferes with all subclasses of STN,
;;;   such as ITC-STN.

;;;   Instead, this system needs to be pulled into a separate subclass, and these tests
;;;   need to operate on that subclass.

(deftest (test10 :itc) ()

  (let ((stn (make-instance 'STN :name 'test10
                            :start-name 'ea)))

    ;; add some variables
    (new-variable stn  :source 'test10
                  :name 'eb :type :event)
    (new-variable stn  :source 'test10
                  :name 'ec :type :event)
    (new-variable stn  :source 'test10
                  :name 'ed :type :event)

    ;;add some constraints
    (insert-new-constraint stn :source 'test10
                           :type :simple-temporal  :start 'ea :end 'eb :lb 1 :ub 6)
    (insert-new-constraint stn :source 'test10
                           :type :simple-temporal :start 'eb :end 'ec :lb 1 :ub 7)
    (insert-new-constraint stn :source 'test10
                           :type :simple-temporal :start 'ea :end 'ed :lb 2 :ub 3)
    (insert-new-constraint stn :source 'test10
                           :type :simple-temporal :start 'ed :end 'eb :lb 2 :ub 3)

    ;;run apsp and test the results
    (test t (apsp-floyd-warshall! stn))
    (test 10 (get-event-pair-ub  (get-event-pair (find-event 'ed stn) (find-event 'ec stn) stn)))
    (test -5 (get-event-pair-ub  (get-event-pair (find-event 'ec stn) (find-event 'ea stn) stn)))))

(deftest (test11 :itc) ()

  "Almost the same test as test10, but is inconsistent."

  (let ((stn (make-instance 'STN :name  'test11
                            :start-name 'ea)))

    ;; add some variables
    (new-variable stn  :source 'test11
                  :name 'eb :type :event)
    (new-variable stn  :source 'test11
                  :name 'ec :type :event)
    (new-variable stn  :source 'test11
                  :name 'ed :type :event)

    ;;add some constraints
    (insert-new-constraint stn :source 'test11
                           :type :simple-temporal :start 'ea :end 'eb :lb 5 :ub 6)
    (insert-new-constraint stn :source 'test11
                           :type :simple-temporal :start 'eb :end 'ec :lb 1 :ub 7)
    (insert-new-constraint stn :source 'test11
                           :type :simple-temporal :start 'ea :end 'ed :lb 1 :ub 2)
    (insert-new-constraint stn :source 'test11
                           :type :simple-temporal :start 'ed :end 'eb :lb 2 :ub 2)

    (test nil  (consistent-stn? stn))))

(deftest (test12 :itc) ()

  "Try out new b>=."

  (test t (b>= +infinity+ 4))
  (test t (b>= +infinity+ -4))
  (test t (b>= +infinity+ +infinity+))
  (test nil (b>= +-infinity+ +infinity+))
  (test t (b>= +infinity+ +-infinity+))
  (test t (b>= +-infinity+ +-infinity+))
  (test t (b>= 6 +-infinity+)))

(deftest (test13 :itc) ()

  "Test out the dispatcher."

  ;;Construct the stn.
  (let ((stn (make-instance 'STN :name  'test13
                            :start-name 'ea)))
    ;; add some variables
    (new-variable stn  :source 'test13
                  :name 'eb :type :event)
    (new-variable stn  :source 'test13
                  :name 'ec :type :event)
    (new-variable stn  :source 'test13
                  :name 'ed :type :event)

    ;;add some constraints
    (insert-new-constraint stn :source 'test13
                           :type :simple-temporal :start 'ea :end 'eb :lb 1 :ub 6)
    (insert-new-constraint stn :source 'test13
                           :type :simple-temporal :start 'eb :end 'ec :lb 1 :ub 7)
    (insert-new-constraint stn :source 'test13
                           :type :simple-temporal :start 'ea :end 'ed :lb 2 :ub 3)
    (insert-new-constraint stn :source 'test13
                           :type :simple-temporal :start 'ed :end 'eb :lb 2 :ub 3)

    ;;  (format t "Result: ~A~%" (offline-dispatch-stn stn))
    (test '((EA (2 3) 0) (ED (4 5) 2) (EB (5 11) 4) (EC (:INFINITY :INFINITY) 5))
      (offline-dispatch-stn stn) :test #'eq-dispatch?
      :fail-info "Dispatched incorrectly: expected ~a, got ~a.")))

(deftest (test14 :itc) ()

  "Test out the dispatcher."

  ;;Construct the stn.
  (let ((stn (make-instance 'STN :name  'test14
                            :start-name 'ea)))

    ;; add some variables
    (new-variable stn :source 'test14
                  :name 'eb :type :event)
    (new-variable stn :source 'test14
                  :name 'ec :type :event)
    (new-variable stn :source 'test14
                  :name 'ed :type :event)
    (new-variable stn :source 'test14
                  :name 'ee :type :event)

    ;;add some constraints
    (insert-new-constraint stn :source 'test14
                           :type :simple-temporal :start 'ea :end 'eb :lb 1 :ub 6)
    (insert-new-constraint stn :source 'test14
                           :type :simple-temporal :start 'eb :end 'ec :lb 1 :ub 7)
    (insert-new-constraint stn :source 'test14
                           :type :simple-temporal :start 'ea :end 'ed :lb 2 :ub 3)
    (insert-new-constraint stn :source 'test14
                           :type :simple-temporal :start 'ed :end 'eb :lb 2 :ub 3)
    (insert-new-constraint stn :source 'test14
                           :type :simple-temporal :start 'ea :end 'ee :lb 0 :ub +infinity+)
    (insert-new-constraint stn :source 'test14
                           :type :simple-temporal :start 'ec :end 'ee :lb 0 :ub 1 )

    (test '((EA (2 3) 0) (ED (4 5) 2) (EB (5 11) 4) (EC (5 6) 5) (EE (:INFINITY :INFINITY) 5))
      (offline-dispatch-stn stn) :test #'eq-dispatch?
      :fail-info "Dispatched incorrectly: expected ~a, got ~a.")))

(deftest (test15 :itc) ()
  "Test out the apsp-floyd-warshall method."
  (let ((stn (make-instance 'STN :name  'test15
                            :start-name 'ea)))

    ;; add some variables
    (new-variable stn  :source 'test15
                  :name 'eb :type :event)
    (new-variable stn  :source 'test15
                  :name 'ec :type :event)

    ;;add some constraints
    (insert-new-constraint stn :source 'test15
                           :type :simple-temporal :start 'ea :end 'eb :lb 5 :ub 10)
    (insert-new-constraint stn :source 'test15
                           :type :simple-temporal :start 'eb :end 'ec :lb 5 :ub 10)
    (insert-new-constraint stn :source 'test15
                           :type :simple-temporal :start 'ea :end 'ec :lb 10 :ub 10)

    ;;run apsp and test the results
    (print-stn! stn)
    ;; Note that this performs APSP update too.
    ;; Different from check-consistent? in ITC-STN.
    (test t (consistent-stn? stn))
    (print-stn! stn)
    (test t (apsp-floyd-warshall! stn))))
