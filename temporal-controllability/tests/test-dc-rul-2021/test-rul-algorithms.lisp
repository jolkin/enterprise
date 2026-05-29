(in-package :temporal-controllability/test)
(in-suite :temporal-controllability/dc)

;;; ----------------------------------------------------------------------
;;; Test cases
;;; ----------------------------------------------------------------------

(test test-simple-non-dc-network ()
  "Test a NON-DC STN"
  (multiple-value-bind (dc conflict) (call-rul-2021 (simple-non-dc-network))
    (assert-non-dc dc conflict)))

(test test-simple-dc-network ()
  "Test a DC STN"
  (multiple-value-bind (dc conflict) (call-rul-2021 (simple-dc-network))
    (assert-dc dc conflict)))

(test test-spacecraft-top-timeline-dc-network ()
  "Test fd-stnu paper Figure 1b top part"
  (multiple-value-bind (dc conflict) (call-rul-2021 (spacecraft-top-timeline-dc-network))
    (assert-dc dc conflict)))

(test test-spacecraft-bottom-timeline-dc-network ()
  "Test fd-stnu paper Figure 1b bottom part"
  (multiple-value-bind (dc conflict) (call-rul-2021 (spacecraft-bottom-timeline-dc-network))
    (assert-dc dc conflict)))

(test test-spacecraft-full-dc-network ()
  "Test fd-stnu paper Figure 1b as a whole"
  (multiple-value-bind (dc conflict) (call-rul-2021 (spacecraft-full-dc-network))
    (assert-dc dc conflict)))

(test test-fast-idc-dc-network ()
  "Test fast-idc paper Figure 2"
  (multiple-value-bind (dc conflict) (call-rul-2021 (fast-idc-dc-network))
    (assert-dc dc conflict)))

(test test-fast-idc-non-dc-network ()
  "Test fast-idc paper Figure 2"
  (multiple-value-bind (dc conflict) (call-rul-2021 (fast-idc-non-dc-network))
    (assert-non-dc dc conflict)))

(test test-rul-figure-2-non-dc-network ()
  "
  Tests rul-2021 paper Figure 2.
  "
  (multiple-value-bind (dc conflict) (call-rul-2021 (rul-figure-2-non-dc-network))
    (assert-non-dc dc conflict)))

(test test-rul-figure-5-non-dc-network ()
  "
  Tests rul-2021 paper Figure 5 non-dc.
  "
  (multiple-value-bind (dc conflict) (call-rul-2021 (rul-figure-5-non-dc-network))
    (assert-non-dc dc conflict)))

(test test-rul-figure-5-dc-network ()
  "
  Tests rul-2021 paper Figure 5 dc.
  "
  (multiple-value-bind (dc conflict) (call-rul-2021 (rul-figure-5-dc-network))
    (assert-dc dc conflict)))

(test test-rul-figure-8-non-dc-network ()
  "
  Tests rul-2021 paper Figure 8 non-dc
  "
  (multiple-value-bind (dc conflict) (call-rul-2021 (rul-figure-8-non-dc-network))
    (assert-non-dc dc conflict)))