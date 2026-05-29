(uiop:define-package #:opsat-v3/test/subsolvers/temporal-networks/mzn-tpns
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:iterate)
  (:import-from #:odo))

(in-package :opsat-v3/test/subsolvers/temporal-networks/mzn-tpns)

(def-suite :opsat-v3/subsolvers/temporal-networks/mzn-tpns :in :opsat-v3)
(in-suite :opsat-v3/subsolvers/temporal-networks/mzn-tpns)

(defun minizinc-installed-p ()
  (ignore-errors
   (zerop (nth-value 2
                     (uiop:run-program
                      '("minizinc" "--help")
                      :ignore-error-status t)))))

(defun call-with-minizinc-installed (thunk)
  (if (minizinc-installed-p)
      (funcall thunk)
      (skip "minizinc not installed")))

(defmacro with-minizinc (() &body body)
  `(call-with-minizinc-installed
    (lambda ()
      ,@body)))


(defun solve-mzn-a-star (pathname)
  (let* ((csp (odo:deserialize pathname))
         (temporal-network-solver (cond
                                    ((odo:annotation csp :fzn/stnu-strong-controllability)
                                     :stnu-strong-controllability)
                                    ((odo:annotation csp :fzn/stnu-dynamic-controllability)
                                     :stnu-dynamic-controllability)
                                    ((odo:annotation csp :fzn/stn-consistency)
                                     :stn-consistency)
                                    ((odo:annotation csp :fzn/pstn-cc-strong-controllability)
                                     :pstn-cc-strong-controllability)
                                    ((odo:annotation csp :fzn/pstn-cc-dynamic-controllability)
                                     :pstn-cc-dynamic-controllability)))
         (constraint-system-description (if temporal-network-solver
                                            *temporal-network-solving-constraint-system-description*
                                            *default-constraint-system-description*))
         (solver (make-csp-solver csp
                                  :search-method :a-star
                                  :constraint-system-description constraint-system-description
                                  :temporal-network-solver temporal-network-solver)))
    (let ((sol (next-solution solver)))
      (when sol (with-output-to-string (s) (odo:write-flatzinc-solution sol :stream s)))
      sol)))

(defun solve-mzn-bb (pathname)
  (let* ((csp (odo:deserialize pathname))
         (temporal-network-solver (cond
                                    ((odo:annotation csp :fzn/stnu-strong-controllability)
                                     :stnu-strong-controllability)
                                    ((odo:annotation csp :fzn/stnu-dynamic-controllability)
                                     :stnu-dynamic-controllability)
                                    ((odo:annotation csp :fzn/stn-consistency)
                                     :stn-consistency)
                                    ((odo:annotation csp :fzn/pstn-cc-strong-controllability)
                                     :pstn-cc-strong-controllability)
                                    ((odo:annotation csp :fzn/pstn-cc-dynamic-controllability)
                                     :pstn-cc-dynamic-controllability)))
         (constraint-system-description (if temporal-network-solver
                                            *temporal-network-solving-constraint-system-description*
                                            *default-constraint-system-description*))
         (solver (make-csp-solver csp
                                  :search-method :branch-and-bound
                                  :constraint-system-description constraint-system-description
                                  :temporal-network-solver temporal-network-solver)))
    (let* ((sol (next-solution solver))
           (best-sol nil))
      (loop :until (null sol)
            :do (with-output-to-string (s) (odo:write-flatzinc-solution sol :stream s))
                (setf best-sol sol)
                (setf sol (next-solution solver)))
      best-sol)))


(test minizinc-tpn
  "TPN without relaxation, has no solution"
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/tpn.mzn")))
      (is (null (solve-mzn-a-star pathname)))
      (is (null (solve-mzn-bb pathname))))))

(test minizinc-tpnu-sc
  "TPNU without relaxation, has no solution with strong controllability checker"
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/tpnu_sc.mzn")))
      (is (null (solve-mzn-a-star pathname)))
      (is (null (solve-mzn-bb pathname))))))

(test minizinc-tpnu-dc
  "TPNU without relaxation, has no solution with dynamic controllability checker"
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/tpnu_dc.mzn")))
      (is (null (solve-mzn-a-star pathname)))
      (is (null (solve-mzn-bb pathname))))))

(test minizinc-relaxable-tpn
  "TPN with relaxable deadline"
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/relaxable_tpn.mzn")))
      (let* ((sol (solve-mzn-a-star pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 30))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "lunch_Y")))))

      (let* ((sol (solve-mzn-bb pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 30))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "lunch_Y"))))))))

(test minizinc-relaxable-tpnu-1-sc
  "TPNU with relaxable deadline and contingent constraints, using strong controllability checker"
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/relaxable_tpnu_1_sc.mzn")))
      (let* ((sol (solve-mzn-a-star pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 48))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "lunch")))))

      (let* ((sol (solve-mzn-bb pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 48))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "lunch"))))))))

(test minizinc-relaxable-tpnu-1-dc
  "TPNU with relaxable deadline and contingent constraints, using dynamic controllability checker"
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/relaxable_tpnu_1_dc.mzn")))
      (let* ((sol (solve-mzn-a-star pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 48))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "lunch")))))

      (let* ((sol (solve-mzn-bb pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 48))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "lunch"))))))))

(test minizinc-relaxable-tpnu-2-sc
  "TPNU with relaxable deadline and contingent constraints, using strong controllability checker"
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/relaxable_tpnu_2_sc.mzn")))
      (let* ((sol (solve-mzn-a-star pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 44))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "lunch")))))

      (let* ((sol (solve-mzn-bb pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 44))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "lunch"))))))))

(test minizinc-relaxable-tpnu-2-dc
  "TPNU with relaxable deadline and requirement constraints, using dynamic controllability checker"
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/relaxable_tpnu_2_dc.mzn")))
      (let* ((sol (solve-mzn-a-star pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 34))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "lunch")))))

      (let* ((sol (solve-mzn-bb pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 34))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "store"))))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "lunch"))))))))

(test minizinc-pstn-sc
  "Chance constrained TPN with probabilistic durations, checking strong controllability."
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/cc_pstn_sc.mzn")))
      (let* ((sol (solve-mzn-a-star pathname)))
        (is (not (null sol)))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "choice")))))

      (let* ((sol (solve-mzn-bb pathname)))
        (is (not (null sol)))
        (is (= 0 (odo:assigned-value (odo:state-space-get sol "choice"))))))))

(test minizinc-pstn-dc
  "Chance constrained TPN with probabilistic durations, checking dynamic controllability."
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/cc_pstn_dc.mzn")))
      (let* ((sol (solve-mzn-a-star pathname)))
        (is (not (null sol)))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "choice")))))

      (let* ((sol (solve-mzn-bb pathname)))
        (is (not (null sol)))
        (is (= 1 (odo:assigned-value (odo:state-space-get sol "choice"))))))))

(test minizinc-relaxable-pstn-sc
  "Chance constrained TPN with probabilistic durations, checking strong controllability."
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/relaxable_cc_pstn_sc.mzn")))
      (let* ((sol (solve-mzn-a-star pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 0.567)))

      (let* ((sol (solve-mzn-bb pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 0.567))))))

(test minizinc-relaxable-pstn-dc
  "Chance constrained TPN with probabilistic durations, checking dynamic controllability."
  (with-minizinc ()
    (let ((pathname (asdf:system-relative-pathname :odo "examples/mzn/tpns/relaxable_cc_pstn_dc.mzn")))
      (let* ((sol (solve-mzn-a-star pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 0.267)))

      (let* ((sol (solve-mzn-bb pathname))
             (relaxation-val (when (odo:annotation sol :relaxation)
                               (odo:relaxation-cost (odo:annotation sol :relaxation)))))
        (is (not (null sol)))
        (is (almost-equal relaxation-val 0.267))))))
(defun almost-equal (val1 val2)
  (< (abs (- val1 val2)) 0.01))
