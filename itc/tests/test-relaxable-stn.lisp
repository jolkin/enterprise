(in-package :ITC)

;;; Test of Constraint System Explanation for ITC

;;; (added by Peng):
;;; Test41 to 49 are the basic tests for modified constraint checking.
;;; The REMOVED? flag is set to NIL for all event successors.
;;; This is so that every edge will be considered during propagation.
;;;; Their edges are relaxed to -1000000 to 1000000 (don't know why +infinity+ doesn't work here).

(deftest (test40-1 :itc) ()

  ;; Test the relaxation def functions.

  (let ((stn (make-instance 'ITC-STN :name  'test40-1   :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test40-1)
    (new-variable stn :name 'e2 :type :event :source 'test40-1)
    (new-variable stn :name 'e3 :type :event :source 'test40-1)

    (let ((ca (insert-new-constraint stn :source 'test40-1
                                     :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0))
          (cb (insert-new-constraint stn :source 'test40-1
                                     :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5))
          (cc (insert-new-constraint stn :source 'test40-1
                                     :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5))
          (cd (insert-new-constraint stn :source 'test40-1
                                     :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 5)))


      (let ((relaxationA (make-instance 'stc-relaxation :constraint ca :relaxing-ub? t :relaxed-ub 5))
            (relaxationB (make-instance 'stc-relaxation :constraint cb :relaxing-lb? t :relaxed-lb 0.5))
            (relaxationC (make-instance 'stc-relaxation :constraint cc :relaxing-lb? t :relaxed-lb 0))
            (relaxationD (make-instance 'stc-relaxation :constraint cd :relaxing-ub? t :relaxed-ub 100)))

        (test nil (check-consistent? stn :initialize? t))

        (apply-relaxation relaxationA)
        (test nil (check-consistent? stn :initialize? t))

        (undo-relaxation relaxationA)
        (test nil (check-consistent? stn :initialize? t))

        (apply-relaxation relaxationB)
        (test t (check-consistent? stn :initialize? t))

        (undo-relaxation relaxationB)
        (test nil (check-consistent? stn :initialize? t))

        (apply-relaxation relaxationC)
        (test t (check-consistent? stn :initialize? t))

        (undo-relaxation relaxationC)
        (test nil (check-consistent? stn :initialize? t))

        (apply-relaxation relaxationD)
        (test t (check-consistent? stn :initialize? t))

        (undo-relaxation relaxationD)
        (test nil (check-consistent? stn :initialize? t))))))


(deftest (test40-2 :itc) ()

  ;; Test the ITC d-edge conflict extracting function.

  ;; BCW 3/30/15: Note: This is the only function that uses keyword :return-negative-cycle?.
  ;;  If this is the only test that fails, its likely because :return-negative-cycle?
  ;;  is broken.
  (let ((stn (make-instance 'ITC-STN :name 'test40-2 :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test40-2)
    (new-variable stn :name 'e2 :type :event :source 'test40-2)
    (new-variable stn :name 'e3 :type :event :source 'test40-2)
    (new-variable stn :name 'e4 :type :event :source 'test40-2)

    (let ((ca (insert-new-constraint stn :source 'test40-2
                                     :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0))
          (cb (insert-new-constraint stn :source 'test40-2
                                     :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5))
          (cc (insert-new-constraint stn :source 'test40-2
                                     :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5))
          (cd (insert-new-constraint stn :source 'test40-2
                                     :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 15))
          (ce (insert-new-constraint stn :source 'test40-2
                                     :type :simple-temporal :start 'e3 :end 'e4 :lb 4 :ub 5))
          (cf (insert-new-constraint stn :source 'test40-2
                                     :type :simple-temporal :start 'e2 :end 'e4 :lb 4 :ub 5)))

      (declare (ignore CA CB CC CD CE CF))

      (multiple-value-bind (consistent? conflicts)
          (check-consistent? stn :initialize? t :return-negative-cycle? t)

        (declare (ignore consistent?))

        (test
            `(nil ("E3->E2[-4](lb)" "E2->E4[5]" "E4->E3[-4](lb)"))
          (list nil (second conflicts))
          :multiple-values nil
          :test #'equal-consistent?-conflict-result
          :fail-info
          "Test 40-2: minimal conflicts is (E3->E2[-4](lb) E2->E4[5] E4->E3[-4](lb))
          : expected ~a, got ~a.")))))


(deftest (test41 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name 'test41 :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test41)
    (new-variable stn :name 'e2 :type :event :source 'test41)
    (new-variable stn :name 'e3 :type :event :source 'test41)

    (insert-new-constraint stn :source 'test41
                           :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0)
    (insert-new-constraint stn :source 'test41
                           :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5)
    (insert-new-constraint stn :source 'test41
                           :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5)
    (insert-new-constraint stn :source 'test41
                           :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 5)

    (initialize! stn)

    (test
        `(nil
          ((ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+)
           (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
           (ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)))

      (check-consistent? stn)

      :multiple-values t
      :test #'equal-consistent?-conflict-result
      :fail-info
      "Test 41: ((E1,E3) for [4,5], (E2,E3) for [4,5], ~
           (E1,E2) for [4,5]) -> Inconsistent (conflict contains all STCs except (Start,E1)): expected ~a, got ~a.")))


(deftest (test42 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name  'test42 :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test42)
    (new-variable stn :name 'e2 :type :event :source 'test42)
    (new-variable stn :name 'e3 :type :event :source 'test42)

    (let ((ca (insert-new-constraint stn :source 'test42
                                     :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0))
          (cb (insert-new-constraint stn :source 'test42
                                     :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5))
          (cc (insert-new-constraint stn :source 'test42
                                     :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5))
          (c2 (insert-new-constraint stn :source 'test42
                                     :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 5)))

      (let ((constraints (list ca cb cc c2)))

        (test
            `((
               (ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
               (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
               (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+)))

          (all-conflicts-of-constraints stn constraints :method :min-unsat)

          :multiple-values nil
          :test #'equal-conflicts
          :fail-info "Test 42: Min-Unsat Conflicts = {(E1,E2)[4,5], (E2,E3)[4,5], (E1,E3)[4,5])}: expected ~a, got ~a.")))))

(deftest (test43 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name  'test43 :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test43)
    (new-variable stn :name 'e2 :type :event :source 'test43)
    (new-variable stn :name 'e3 :type :event :source 'test43)

    (let ((ca (insert-new-constraint stn :source 'test43
                                     :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0))
          (cb (insert-new-constraint stn :source 'test43
                                     :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5))
          (cc (insert-new-constraint stn :source 'test43
                                     :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5))
          (c2 (insert-new-constraint stn :source 'test43
                                     :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 5)))

      (let ((constraints (list ca cb cc c2)))

        (test
            `(
              (ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
              (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
              (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+))

          (conflict-of-constraints stn constraints
                                   :method :rePlayXplain)

          :multiple-values nil
          :test #'equal-conflict
          :fail-info "Test 43: rePlayXplain Conflicts = {(E1,E2)[4,5], (E2,E3)[4,5], (E1,E3)[4,5])}: expected ~a, got ~a.")))))


(deftest (test44 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name  'test44 :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test44)
    (new-variable stn :name 'e2 :type :event :source 'test44)
    (new-variable stn :name 'e3 :type :event :source 'test44)

    (let ((ca (insert-new-constraint stn :source 'test44
                                     :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0))
          (cb (insert-new-constraint stn :source 'test44
                                     :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5))
          (cc (insert-new-constraint stn :source 'test44
                                     :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5))
          (c2 (insert-new-constraint stn :source 'test44
                                     :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 5)))
      (let ((constraints (list ca cb cc c2)))

        (test
            `(
              (ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
              (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
              (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+))

          (Preferred-conflict-of-constraints stn
                                             constraints
                                             :method :PreferredConflict)

          :multiple-values nil
          :test #'equal-conflict
          :fail-info "Test 44: PreferredConflict Conflicts = {(E1,E2)[4,5], (E2,E3)[4,5], (E1,E3)[4,5])}: expected ~a, got ~a.")))))


(deftest (test45 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name  'test45 :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test45)
    (new-variable stn :name 'e2 :type :event :source 'test45)
    (new-variable stn :name 'e3 :type :event :source 'test45)

    (let ((ca (insert-new-constraint stn :source 'test45
                                     :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0))
          (cb (insert-new-constraint stn :source 'test45
                                     :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5))
          (cc (insert-new-constraint stn :source 'test45
                                     :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5))
          (c2 (insert-new-constraint stn :source 'test45
                                     :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 5)))
      (let ((constraints (list ca cb cc c2)))

        (test
            `(
              (ITC-STC :start start :end e1 :lb 0 :ub 0 :guard ,+true+)
              (ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
              (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+))

          (preferred-relaxation-of-constraints stn constraints
                                               :method :PreferredRelax)

          :multiple-values nil
          :test #'equal-relaxation
          :fail-info "Test 45: PreferredRelax relaxation = (START,E1)[0,0], (E1,E2)[4,5], (E2,E3)[4,5]): expected ~a, got ~a.")))))


(deftest (test46 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name  'test46 :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test46)
    (new-variable stn :name 'e2 :type :event :source 'test46)
    (new-variable stn :name 'e3 :type :event :source 'test46)

    (let ((ca (insert-new-constraint stn :source 'test46
                                     :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0))
          (cb (insert-new-constraint stn :source 'test46
                                     :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5))
          (cc (insert-new-constraint stn :source 'test46
                                     :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5))
          (c2 (insert-new-constraint stn :source 'test46
                                     :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 5)))
      (let ((constraints (list ca cb cc c2)))

        (test
            `((ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
              (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
              (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+))

          (preferred-conflict-of-constraints stn constraints
                                             :method :LexQuicXplain)

          :multiple-values nil
          :test #'equal-conflict
          :fail-info "Test 46: PreferredConflict conflict = ~
                       {(E1,E2)[4,5], (E2,E3)[4,5],  (E1,E3)[4,5])}: expected ~a, got ~a.")))))


(deftest (test47 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name  'test47 :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test47)
    (new-variable stn :name 'e2 :type :event :source 'test47)
    (new-variable stn :name 'e3 :type :event :source 'test47)

    (let ((ca (insert-new-constraint stn :source 'test47
                                     :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0))
          (cb (insert-new-constraint stn :source 'test47
                                     :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5))
          (cc (insert-new-constraint stn :source 'test47
                                     :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5))
          (c2 (insert-new-constraint stn :source 'test47
                                     :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 5)))
      (let ((constraints (list ca cb cc c2)))

        (test
            `(((((ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
                 (ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
                 (ITC-STC :start start :end e1 :lb 0 :ub 0 :guard ,+true+))

                ((ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+)))

               (((ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
                 (ITC-STC :start start :end e1 :lb 0 :ub 0 :guard ,+true+)
                 (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+))

                ((ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)))

               (((ITC-STC :start start :end e1 :lb 0 :ub 0 :guard ,+true+)
                 (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
                 (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+))

                ((ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+))))

              (((ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
                (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
                (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+))))

          (CS::all-explanations-and-conflicts-of-constraints stn constraints :method :daa-min-unsat)

          :multiple-values T
          :test #'equal-explanations-and-conflicts
          :fail-info "Test 47: daa-min-unsat explanations and conflicts: expected ~a, got ~a.")))))


(deftest (test48 :itc) ()

  (let ((stn (make-instance 'ITC-STN :name  'test48 :start-name 'START)))

    (new-variable stn :name 'e1 :type :event :source 'test48)
    (new-variable stn :name 'e2 :type :event :source 'test48)
    (new-variable stn :name 'e3 :type :event :source 'test48)

    (let ((ca (insert-new-constraint stn :source 'test48
                                     :type :simple-temporal :start 'start :end 'e1 :lb 0 :ub 0))
          (cb (insert-new-constraint stn :source 'test48
                                     :type :simple-temporal :start 'e1 :end 'e2 :lb 4 :ub 5))
          (cc (insert-new-constraint stn :source 'test48
                                     :type :simple-temporal :start 'e2 :end 'e3 :lb 4 :ub 5))
          (c2 (insert-new-constraint stn :source 'test48
                                     :type :simple-temporal :start 'e1 :end 'e3 :lb 4 :ub 5)))
      (let ((constraints (list ca cb cc c2)))

        (test
            `(((((ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
                 (ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
                 (ITC-STC :start start :end e1 :lb 0 :ub 0 :guard ,+true+))

                ((ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+)))

               (((ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
                 (ITC-STC :start start :end e1 :lb 0 :ub 0 :guard ,+true+)
                 (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+))

                ((ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)))

               (((ITC-STC :start start :end e1 :lb 0 :ub 0 :guard ,+true+)
                 (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)
                 (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+))

                ((ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+))))

              (((ITC-STC :start e1 :end e2 :lb 4 :ub 5 :guard ,+true+)
                (ITC-STC :start e2 :end e3 :lb 4 :ub 5 :guard ,+true+)

                (ITC-STC :start e1 :end e3 :lb 4 :ub 5 :guard ,+true+))))

          (representative-explanations-of-constraints
           stn constraints
           :method :representativeXPlain)

          :multiple-values T
          :test #'equal-explanations-and-conflicts
          :fail-info "Test 48: representative explanations and conflicts: expected ~a, got ~a.")))))
